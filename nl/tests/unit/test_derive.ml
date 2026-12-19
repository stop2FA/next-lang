(* Derivers (08 §3): the type-form parser, the show deriver, sig items. *)

let read1 s =
  match (Nl.Reader.read_string ~file:"t.nl" s).tops with
  | [ t ] -> t.Nl.Sexp.form
  | _ -> failwith "read1: expected one form"

let counter () =
  let n = ref 100 in
  fun () -> incr n; !n

let expand_type s = Nl.Derive.expand_type ~fresh_mark:(counter ()) (read1 s)
let dcodes ds = List.map Nl.Diag.code ds
let show_codes = String.concat ","

let head (sx : Nl.Sexp.t) =
  match sx.node with
  | List (_, a :: b :: _) -> (
      match (Nl.Sexp.ident_name a, Nl.Sexp.ident_name b) with Some a, Some b -> a ^ " " ^ b | _ -> "?")
  | _ -> "?"

let init () =
  Run.register "derive: parse_type_form reads fields, attrs and derivers" (fun () ->
    match
      Nl.Derive_util.parse_type_form
        (read1 "(type cfg (record (x : int (key \"ex\") (default 0)) (mutable f : (-> int int) (opaque))) (derive show))")
    with
    | Error ds -> failwith (show_codes (dcodes ds))
    | Ok ([ ti ], derivers) ->
        Run.eq ti.name "cfg";
        Run.eq ti.group [ "cfg" ];
        Run.eq derivers [ "show" ];
        (match ti.fields with
        | [ x; f ] ->
            Run.eq x.fname "x";
            Run.eq x.key "ex";
            Run.eq (Option.map Nl.Sexp.to_string x.default) (Some "0");
            Run.eq x.opaque false;
            Run.eq f.fname "f";
            Run.eq f.key "f";
            Run.eq f.opaque true;
            Run.eq f.mutable_ true
        | _ -> failwith "fields")
    | Ok _ -> failwith "one type");
  Run.register "derive: show on a record generates pp- and show-" (fun () ->
    let forms, ds = expand_type "(type point (record (x : int) (y : int)) (derive show))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:(String.concat ",") (List.map head forms) [ "fn pp-point"; "fn show-point" ];
    Run.contains (Nl.Sexp.to_string (List.hd forms)) "Format.pp-record";
    (* every binder is marked, the definition names are not *)
    Run.contains (Nl.Sexp.to_string (List.hd forms)) "(fn pp-point ((fmt#101 : Format.formatter) (v#101 : point)) : unit";
    Run.contains (Nl.Sexp.to_string (List.nth forms 1)) "(fn show-point ((v#102 : point)) : string (Format.to-string pp-point v#102))");
  Run.register "derive: unknown deriver is expand/derive-unknown" (fun () ->
    let forms, ds = expand_type "(type point (record (x : int)) (derive shwo))" in
    Run.eq forms [];
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unknown" ];
    let d = List.hd ds in
    Run.eq d.primary.path [ 0; 3; 1 ];
    Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) [ "use show" ]);
  Run.register "derive: function field without opaque is expand/derive-function-field" (fun () ->
    let forms, ds = expand_type "(type h (record (f : (-> int int)) (n : int)) (derive show))" in
    Run.eq forms [];
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-function-field" ];
    Run.eq (List.hd ds).primary.path [ 0; 2; 1 ]);
  Run.register "derive: gadt is expand/derive-gadt" (fun () ->
    let _, ds = expand_type "(type (expr a) (gadt (Lit ((n : int)) (expr int))) (derive show))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-gadt" ];
    Run.contains (List.hd ds).message "cannot derive `show` for GADT `expr`");
  Run.register "derive: unknown attribute is expand/derive-attr" (fun () ->
    let _, ds = expand_type "(type p (record (x : int (keyy \"a\"))) (derive show))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-attr" ];
    Run.eq (List.hd ds).primary.path [ 0; 2; 1; 3 ]);
  Run.register "derive: ref field is expand/derive-unsupported" (fun () ->
    let forms, ds = expand_type "(type c (record (n : (ref int))) (derive show))" in
    Run.eq forms [];
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported" ];
    Run.eq (List.hd ds).message "`show` cannot derive for field n : (ref int); mark it (opaque)");
  Run.register "derive: sig_items rewrites a derive type item" (fun () ->
    let items, ds = Nl.Derive.sig_items (read1 "(type (t a) (derive show))") in
    Run.eq ds [];
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))";
        "(val pp-t : (-> (-> Format.formatter a unit) Format.formatter (t a) unit))";
        "(val show-t : (-> (-> Format.formatter a unit) (t a) string))" ];
    let same, _ = Nl.Derive.sig_items (read1 "(val x : int)") in
    Run.eq (List.map Nl.Sexp.to_string same) [ "(val x : int)" ]);
  Run.register "derive: stub" (fun () ->
    Run.eq (Nl.Sexp.to_string (Nl.Derive.stub ~type_name:"point" ~deriver:"show")) "(derived point show)");
  Run.register "derive: hygiene, a field named fmt and a type parameter f" (fun () ->
    let forms, ds = expand_type "(type (box f) (record (fmt : f) (v : int)) (derive show))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.contains (Nl.Sexp.to_string (List.hd forms)) "(tuple \"fmt\" (lambda ((f#101 : Format.formatter)) (pp-f#101 f#101 (. v#101 fmt))))";
    Run.eq ~show:show_codes (Testlib.codes "(type (box f) (record (fmt : f) (v : int)) (derive show))\n(val s : string (show-box Format.pp-int {fmt 1 v 2}))") [])
;
  Run.register "derive: eq on a two-constructor variant has a fallback arm" (fun () ->
    let src = "(type shape (| (Circle float) (Rect float float)) (derive eq))\n(val b : bool (equal-shape (Circle 1.0) (Rect 1.0 2.0)))" in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    let forms, ds = expand_type "(type shape (| (Circle float) (Rect float float)) (derive eq))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.contains (Nl.Sexp.to_string (List.hd forms)) "(_ false)");
  Run.register "derive: eq on a single-constructor variant has no fallback arm" (fun () ->
    let src = "(type w (| (W int)) (derive eq))\n(val b : bool (equal-w (W 1) (W 2)))" in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    let forms, _ = expand_type "(type w (| (W int)) (derive eq))" in
    Run.eq (try Run.contains (Nl.Sexp.to_string (List.hd forms)) "(_ false)"; true with Failure _ -> false) false);
  Run.register "derive: compare on records nests by field order" (fun () ->
    let forms, ds = expand_type "(type p (record (x : int) (y : string)) (derive compare))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.contains (Nl.Sexp.to_string (List.hd forms))
      "(let ((c#101 (Int.compare (. a#101 x) (. b#101 x)))) (if (<> c#101 0) c#101 (String.compare (. a#101 y) (. b#101 y))))");
  Run.register "derive: hash-T calls hash-fold-T with Hash.init" (fun () ->
    let forms, ds = expand_type "(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive hash))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:(String.concat ",") (List.map head forms) [ "fn hash-fold-tree"; "fn hash-tree" ];
    Run.contains (Nl.Sexp.to_string (List.nth forms 1))
      "(Hash.finish (hash-fold-tree hash-fold-a#102 Hash.init v#102))");
  Run.register "derive: eq rejects an error-row result field" (fun () ->
    let _, ds = expand_type "(type r (record (x : (result int (| (Bad))))) (derive eq))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported" ])
;
  Run.register "derive: result and array elements check and emit for eq, compare and hash" (fun () ->
    let src =
      "(type m (record (r : (result int string)) (a : (array int))) (derive eq compare hash))\n\
       (fn mk ((r : (result int string)) (a : (array int))) : m {r r a a})\n\
       (fn e ((x : m) (y : m)) : bool (equal-m x y))\n\
       (fn c ((x : m) (y : m)) : int (compare-m x y))\n\
       (fn h ((x : m)) : int (hash-m x))"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) []);
  Run.register "derive: a mutually recursive group derives eq, compare and hash" (fun () ->
    let src =
      "(type expr (| (Num int) (Let binding expr)) (derive eq compare hash)\n\
      \  (and binding (record (name : string) (body : expr))))\n\
       (fn e ((x : expr) (y : expr)) : bool (equal-expr x y))\n\
       (fn c ((x : binding) (y : binding)) : int (compare-binding x y))\n\
       (fn h ((x : expr)) : int (hash-expr x))"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) []);
  Run.register "derive: sig_items for eq compare hash gives the four vals" (fun () ->
    let items, ds = Nl.Derive.sig_items (read1 "(type (t a) (derive eq compare hash))") in
    Run.eq ds [];
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))";
        "(val equal-t : (-> (-> a a bool) (t a) (t a) bool))";
        "(val compare-t : (-> (-> a a int) (t a) (t a) int))";
        "(val hash-fold-t : (-> (-> int a int) int (t a) int))";
        "(val hash-t : (-> (-> int a int) (t a) int))" ]);
  Run.register "derive: of-yojson record uses let? over member? lookups" (fun () ->
    let forms, ds = expand_type "(type point (record (x : int) (y : int (default 0))) (derive yojson))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:show_codes (List.map head forms) [ "fn point-to-yojson"; "fn point-of-yojson" ];
    let dec = Nl.Sexp.to_string (List.nth forms 1) in
    Run.contains dec "(let? ((f-x#";
    Run.contains dec "(Yojson.Safe.member? \"x\" kvs#";
    Run.contains dec "(Error (Json_error \"point: missing field x\"))";
    Run.contains dec "(Ok 0)";
    Run.contains dec "(Json_error \"point: expected object\")";
    Run.contains dec ": (result point (| (Json_error string)))");
  Run.register "derive: opaque without default under yojson is expand/derive-attr" (fun () ->
    let _, ds = expand_type "(type h (record (id : int) (f : (-> int int) (opaque))) (derive yojson))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-attr" ];
    Run.contains (List.hd ds).Nl.Diag.message "opaque field f needs (default e)";
    let _, ds = expand_type "(type h (record (id : int) (f : (-> int int) (opaque))) (derive sexp))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-attr" ]);
  Run.register "derive: yojson and sexp reject an error-row result" (fun () ->
    List.iter
      (fun d ->
        let _, ds = expand_type (Printf.sprintf "(type r (record (x : (result int (| (Bad))))) (derive %s))" d) in
        Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported" ])
      [ "yojson"; "sexp" ]);
  Run.register "derive: yojson and sexp typecheck and emit for records, variants, parameters" (fun () ->
    let src =
      "(type point (record (x : int) (y : int (default 0)) (z : string (key \"zed\") (default \"\"))) (derive yojson sexp))\n\
       (type shape (| (Circle float) (Rect float float) Empty) (derive yojson sexp))\n\
       (type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive yojson sexp))\n\
       (type misc (record (l : (list int)) (a : (array int)) (o : (option int)) (t : (tuple int bool)) (r : (result int string)) (u : unit) (c : char) (f : float) (b : bool)) (derive yojson sexp))\n\
       (type h (record (id : int) (cb : (-> int int) (opaque) (default (lambda ((n : int)) n)))) (derive yojson sexp))\n\
       (val a : Yojson.Safe.t (point-to-yojson {x 1 y 2 z \"q\"}))\n\
       (val s : Sexp.t (tree-to-sexp (lambda ((n : int)) (Sexp.Atom (Int.to_string n))) Leaf))"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) []);
  Run.register "derive: sig_items for yojson and sexp give the four vals" (fun () ->
    let items, ds = Nl.Derive.sig_items (read1 "(type (t a) (derive yojson sexp))") in
    Run.eq ds [];
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))";
        "(val t-to-yojson : (-> (-> a Yojson.Safe.t) (t a) Yojson.Safe.t))";
        "(val t-of-yojson : (-> (-> Yojson.Safe.t (result a (| (Json_error string)))) Yojson.Safe.t (result (t a) (| (Json_error string)))))";
        "(val t-to-sexp : (-> (-> a Sexp.t) (t a) Sexp.t))";
        "(val t-of-sexp : (-> (-> Sexp.t (result a (| (Sexp_error string)))) Sexp.t (result (t a) (| (Sexp_error string)))))" ]);
  Run.register "derive: a macro call in a (default e) is expanded before it is spliced" (fun () ->
    let src = "(type p (record (x : int) (y : int (default (->> 1 (+ 2))))) (derive yojson sexp))\n(val j : Yojson.Safe.t (p-to-yojson {x 1 y 2}))" in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [])
;
  Run.register "derive: gen on a recursive variant uses sized/fix with a base case" (fun () ->
    let src =
      "(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive gen))\n\
       (val g : (Gen.t (tree int)) (gen-tree Gen.int))"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let forms, ds = expand_type "(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive gen))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    let s = Nl.Sexp.to_string (List.hd forms) in
    Run.contains s "(Gen.sized (Gen.fix (lambda ((self#101 : (-> int (Gen.t (tree a)))) (n#101 : int))";
    Run.contains s "(if (<= n#101 0) (Gen.return Leaf) (Gen.oneof [(Gen.return Leaf)";
    Run.contains s "(self#101 (Gen.half n#101))");
  Run.register "derive: gen on a type recursive under list shares the fuel among the elements" (fun () ->
    let src =
      "(type rose (| Leaf (Rose int (list rose)) (Forest (array (tuple int rose)))) (derive gen))\n\
       (val g : (Gen.t rose) gen-rose)"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let forms, ds = expand_type "(type rose (| Leaf (Rose int (list rose)) (Forest (array (tuple int rose)))) (derive gen))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    let s = Nl.Sexp.to_string (List.hd forms) in
    Run.contains s "(Gen.list-sized (lambda ((m#101 : int)) (self#101 m#101)) n#101)";
    Run.contains s "(Gen.map Array.of_list (Gen.list-sized (lambda ((m#101 : int))";
    Run.fails (fun () -> Run.contains s "(Gen.list (self"));
  Run.register "derive: gen on a mutually recursive group is expand/derive-unsupported" (fun () ->
    let _, ds =
      expand_type
        "(type expr (| (Num int) (Let binding expr)) (derive gen)\n  (and binding (record (name : string) (body : expr))))"
    in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported"; "expand/derive-unsupported" ];
    Run.contains (List.hd ds).Nl.Diag.message "gen cannot derive for expr: ";
    Run.contains (List.hd ds).Nl.Diag.message "write gen-expr by hand");
  Run.register "derive: gen on a recursive record or all-recursive variant is unsupported" (fun () ->
    let check src reason by_hand =
      let _, ds = expand_type src in
      Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported" ];
      let m = (List.hd ds).Nl.Diag.message in
      Run.contains m reason;
      Run.contains m by_hand
    in
    check "(type n (record (next : (option n))) (derive gen))" "recursive record or alias" "write gen-n by hand";
    check "(type l (| (Cons l l)) (derive gen))" "no base case" "write gen-l by hand";
    check "(type f (record (k : (-> int int) (opaque))) (derive gen))" "function-typed field" "write gen-f by hand";
    check "(type r (record (x : (result int (| (Bad))))) (derive gen))" "an error row" "mark it (opaque)");
  Run.register "derive: gen on a record builds nested pairs" (fun () ->
    let src =
      "(type p (record (x : int) (y : string) (z : (list bool)) (k : (-> int int) (opaque) (default (lambda ((n : int)) n)))\n\
      \  (a : (array int)) (r : (result int string)) (t : (tuple int char))) (derive gen))\n\
       (val g : (Gen.t p) gen-p)"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let big, _ =
      expand_type
        "(type p (record (k : (-> int int) (opaque) (default (lambda ((n : int)) n))) (a : (array int)) (r : (result int string)) (t : (tuple int char))) (derive gen))"
    in
    let s = Nl.Sexp.to_string (List.hd big) in
    Run.contains s "(Gen.return (lambda ((n : int)) n))";
    Run.contains s "(Gen.map Array.of_list (Gen.list Gen.int))";
    Run.contains s "(Gen.oneof [(Gen.map (lambda ((x#101 : int)) (Ok x#101)) Gen.int)";
    Run.contains s "(Gen.pair Gen.int Gen.char)";
    let forms, _ = expand_type "(type p (record (x : int) (y : string) (z : bool)) (derive gen))" in
    Run.contains (Nl.Sexp.to_string (List.hd forms))
      "(val gen-p : (Gen.t p) (Gen.map (lambda ((p#101 : (tuple int (tuple string bool)))) (let (((tuple x0#101 (tuple x1#101 x2#101)) p#101)) {x x0#101 y x1#101 z x2#101})) (Gen.pair Gen.int (Gen.pair Gen.string Gen.bool))))");
  Run.register "derive: sig_items for gen gives the val" (fun () ->
    let items, _ = Nl.Derive.sig_items (read1 "(type (t a) (derive gen))") in
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))"; "(val gen-t : (-> (Gen.t a) (Gen.t (t a))))" ])

let () =
  Run.register "derive: nl vocab's generates match what each deriver defines" (fun () ->
    List.iter
      (fun (d, _) ->
        let items, ds = Nl.Derive.expand_type_items ~fresh_mark:(counter ()) (read1 (if d = "sql-conflict" then "(type t (| A) (derive sql-conflict))" else Printf.sprintf "(type t (record (x : int)) (derive %s))" d)) in
        if ds <> [] then failwith (d ^ ": " ^ show_codes (dcodes ds));
        let generates = Nl.Tools.deriver_generates d in
        let expected = List.map (fun g -> String.concat "t" (String.split_on_char 'T' g)) generates in
        Run.eq ~show:(String.concat ",") (List.sort compare (List.map (fun (i : Nl.Derive.item) -> i.fn) items)) (List.sort compare expected))
      Nl.Derive.all)

(* nl vocab --json carries examples, never a doc or example key *)
let () =
  Run.register "derive: nl vocab json carries examples, never doc" (fun () ->
    let j = Nl.Tools.vocab_json () in
    let rec no_doc = function
      | `Assoc kv -> List.iter (fun (k, v) -> if k = "doc" || k = "example" then failwith ("key " ^ k); no_doc v) kv
      | `List l -> List.iter no_doc l
      | _ -> ()
    in
    no_doc j;
    let field k = function `Assoc kv -> List.assoc k kv | _ -> failwith "not an object" in
    let named n l = List.find (fun o -> field "name" o = `String n) (match l with `List l -> l | _ -> []) in
    Run.eq (field "examples" (named "List.nth?" (field "bindings" j)))
      (`List [ `String "(= (List.nth? [1 2] 5) None)"; `String "(= (List.nth? [1 2] 1) (Some 2))" ]);
    Run.eq (field "examples" (named "->" (field "macros" j))) (`List [ `String "(-> x step rest ...)" ]);
    Run.eq (field "examples" (named "fn" (field "macros" j))) (`List []);
    Run.eq (field "examples" (named "show" (field "derivers" j))) (`List [ `String "(derive show)" ]);
    Run.eq (Nl.Tools.example_expr "(example (= 1 1))") "(= 1 1)";
    Run.eq (Nl.Tools.example_expr "(example\n  (= 1 1))") "(= 1 1)";
    Run.eq (Nl.Tools.example_expr "(example(= 1 1))") "(= 1 1)";
    Run.eq (Nl.Tools.example_expr "(example\012(= 1 1)\r)") "(= 1 1)";
    Run.eq (Nl.Tools.example_expr "(examples x)") "(examples x)");
  Run.register "derive: nl sig examples: a .nl's (example ..) under the nearest preceding definition, a prelude module's from its .nli" (fun () ->
    let src = "(example (= 1 1))\n(fn inc ((x : int)) : int (+ x 1))\n(example (= (inc 1) 2))\n(example\n  (= (inc 0) 1))\n(val k : int 3)\n" in
    let sig_items src =
      let a = Nl.Driver.analyse ~file:"t.nl" src in
      match a.tast with Some f -> Nl.Tools.file_items ~file:"t.nl" ~src a f | None -> failwith "check"
    in
    let shown items = List.map (fun (i : Nl.Tools.item) -> i.name ^ "=" ^ String.concat ";" i.examples) items in
    let leading, items = sig_items src in
    Run.eq leading [ "(= 1 1)" ];
    Run.eq ~show:(String.concat "|") (shown items) [ "inc=(= (inc 1) 2);(= (inc 0) 1)"; "k=" ];
    let leading, items = sig_items "(fn two ((x : int)) : int (+ x 2))\n(example (-> 2 (+ 1) (= 3)))\n(example (cond ((= (two 0) 2) true) (else false)))\n" in
    Run.eq leading [];
    Run.eq ~show:(String.concat "|") (shown items) [ "two=(-> 2 (+ 1) (= 3));(cond ((= (two 0) 2) true) (else false))" ];
    let src =
      "(defmacro same\n  :usage \"(same a b)\"\n  ((_ a b) (= a b)))\n\n(fn three ((x : int)) : int (+ x 3))\n(example (same (three 0) 3))\n"
    in
    let _, items = sig_items src in
    Run.eq ~show:(String.concat "|") (shown items) [ "same=(same a b)"; "three=(same (three 0) 3)" ];
    let src = "(defmacro claim :usage \"(claim 1 1)\" ((_ a b) (example (= a b))))\n(fn one ((x : int)) : int x)\n(claim (one 1) 1)\n(claim 1   (one 1))\n" in
    let _, items = sig_items src in
    Run.eq ~show:(String.concat "|") (shown items) [ "claim=(claim 1 1)"; "one=(= (one 1) 1);(= 1 (one 1))" ];
    let _, items = sig_items "(fn a ((x : int)) : int x)\n(defmacro m :usage \"(m 1)\" ((_ x) (a x)))\n(example (= (m 1) 1))\n(module M (fn b ((x : int)) : int x) (example (= (b 2) 2)))\n" in
    Run.eq ~show:(String.concat "|") (shown items) [ "a=(= (m 1) 1)"; "m=(m 1)"; "M=" ];
    let nth = List.find (fun (i : Nl.Tools.item) -> i.name = "nth?") (Nl.Tools.prelude_items "List") in
    Run.eq nth.examples [ "(= (List.nth? [1 2] 5) None)"; "(= (List.nth? [1 2] 1) (Some 2))" ])

(* the refusal table *)
let () =
  let derive_codes d ty = dcodes (snd (expand_type (Printf.sprintf "(type r (record (f : %s)) (derive %s))" ty d))) in
  let msgs d ty = List.map (fun (x : Nl.Diag.t) -> x.message) (snd (expand_type (Printf.sprintf "(type r (record (f : %s)) (derive %s))" ty d))) in
  Run.register "derive: provenance refusal table" (fun () ->
    let refuse ty ds why =
      List.iter
        (fun d ->
          Run.eq ~show:show_codes (derive_codes d ty) [ "expand/derive-unsupported" ];
          Run.contains (List.hd (msgs d ty)) why)
        ds
    in
    let all7 = [ "show"; "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen" ] in
    refuse "Req.text" [ "show"; "yojson"; "sexp"; "gen" ] "`Req.text` holds request text; print it with `Req.unchecked` or mark the field `(opaque)`";
    refuse "(option Req.text)" [ "show" ] "`Req.text` holds request text";
    refuse "Secret.t" all7 "`Secret.t` is never printed, serialised, compared structurally or generated; mark the field `(opaque)`";
    List.iter (fun t -> refuse t [ "yojson"; "sexp"; "gen" ] "decode into `string` and build with `Html.text`/`Url.of-string?`") [ "Html.t"; "Url.t" ];
    refuse "Req.json" all7 "`Req.json` is a request body; decode it with `(derive of-req-json)` or mark the field `(opaque)`";
    refuse "(list Req.json)" [ "show"; "eq" ] "`Req.json` is a request body";
    Run.eq ~show:show_codes (derive_codes "of-req-json" "(option Req.json)") [];
    (* allowed ones are not refused *)
    List.iter (fun d -> Run.eq ~show:show_codes (derive_codes d "Req.text") []) [ "eq"; "compare"; "hash" ];
    List.iter (fun t -> List.iter (fun d -> Run.eq ~show:show_codes (derive_codes d t) []) [ "show"; "eq"; "compare"; "hash" ]) [ "Html.t"; "Url.t" ];
    (* (opaque) skips the field *)
    List.iter
      (fun (d, t) ->
        let _, ds = expand_type (Printf.sprintf "(type r (record (f : %s (opaque))) (derive %s))" t d) in
        Run.eq ~show:show_codes (dcodes ds) [])
      [ ("show", "Req.text"); ("eq", "Secret.t"); ("hash", "Html.t") ]);
  Run.register "derive: allowed provenance derivers resolve to the prelude hooks and check clean" (fun () ->
    let src =
      "(type r (record (a : Req.text) (h : Html.t) (u : Url.t)) (derive eq compare hash))\n\
       (type r2 (record (h2 : Html.t) (u2 : Url.t)) (derive show))\n\
       (type s (record (k3 : Secret.t (opaque)) (n3 : int)) (derive show eq))\n"
    in
    Run.eq ~show:show_codes (Testlib.codes src) []);
  Run.register "derive: Decimal hooks resolve for every deriver and the derived code is refinement-clean" (fun () ->
    let src =
      "(type lot (record (qty : Decimal.micros) (entry : Decimal.ticks) (fee : Decimal.cents) (pl : Decimal.pnl) (r : Decimal.bp))\n\
       \  (derive show eq compare hash yojson sexp))\n"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (Testlib.refine_codes src) [];
    (* the hooks the deriver names are the ones the module provides *)
    let forms, _ = expand_type src in
    let text = String.concat "\n" (List.map Nl.Sexp.to_string forms) in
    List.iter (Run.contains text)
      [ "Decimal.pp-micros"; "Decimal.equal-ticks"; "Decimal.compare-cents"; "Decimal.hash-fold-pnl";
        "Decimal.micros-to-yojson"; "Decimal.bp-of-yojson"; "Decimal.cents-to-sexp"; "Decimal.pnl-of-sexp" ]);
  Run.register "derive: Decimal.gen-<a> is a typed generator (Gen.t of the alias)" (fun () ->
    let src = "(val g : (Gen.t Decimal.micros) Decimal.gen-micros)\n(val h : (Gen.t Decimal.bp) Decimal.gen-bp)\n" in
    Run.eq ~show:show_codes (Testlib.codes src) []);
  Run.register "derive: a decoder hook through a let? over a match keeps the payload refinement (vc join)" (fun () ->
    let src =
      "(type lot (record (qty : Decimal.micros)))\n\
       (fn c ((j : Yojson.Safe.t)) : (result lot (| (Json_error string)))\n\
       \  (let? ((q (match (Some j) ((Some k) (Decimal.micros-of-yojson k)) (None (Error (Json_error \"x\"))))))\n\
       \    (Ok {qty q})))\n"
    in
    Run.eq ~show:show_codes (Testlib.refine_codes src) [];
    (* a join with an unrefined arm gives no refinement *)
    let bad =
      "(type lot (record (qty : Decimal.micros)))\n\
       (fn c ((j : Yojson.Safe.t) (n : int)) : (result lot (| (Json_error string)))\n\
       \  (let? ((q (match (Some j) ((Some k) (Decimal.micros-of-yojson k)) (None (Ok n)))))\n\
       \    (Ok {qty q})))\n"
    in
    Run.eq ~show:show_codes (Testlib.refine_codes bad) [ "refine/violated" ];
  Run.register "derive: the match-join payload rule is sound (differing substitutions, refined error payloads)" (fun () ->
    let post src = Run.eq ~show:show_codes (Testlib.refine_codes src) [ "refine/postcondition" ] in
    let g = "(fn g ((n : int)) : (option {r : int | (<= r n)}) (Some n))\n" in
    post (g ^ "(fn f ((k : int)) : {r : int | (<= r 5)}\n  (let ((x (match k (0 (g 5)) (_ (g k)))))\n    (match x ((Some r) r) (None 0))))\n");
    post (g ^ "(fn f ((b : bool)) : {r : int | (<= r 5)}\n  (let ((x (match b (true (g 5)) (false (g 100)))))\n    (match x ((Some r) r) (None 0))))\n");
    post "(fn h ((n : int)) : (result int {e : int | (> e 0)}) (if (> n 0) (Ok n) (Error 1)))\n(fn f ((b : bool) (n : int)) : {r : int | (> r 0)}\n  (let ((x (match b (true (h n)) (false (Error 0)))))\n    (match x ((Ok _) 1) ((Error e) e))))\n")
  )

(* (derive of-req-json) *)
let () =
  let msgs src = List.map (fun (x : Nl.Diag.t) -> x.message) (snd (expand_type src)) in
  let string_refusal = "under `of-req-json` a string field is request text: type it `Req.text` or mark it `(opaque)`" in
  Run.register "derive: of-req-json is decoder-only over Req.view-json and Req.member?" (fun () ->
    let forms, ds = expand_type "(type point (record (x : Req.text) (n : int (key \"num\") (default 0))) (derive of-req-json))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:show_codes (List.map head forms) [ "fn point-of-req-json" ];
    let dec = Nl.Sexp.to_string (List.hd forms) in
    List.iter (Run.contains dec)
      [ ": (result point (| (Json_error string)))"; "(j#101 : Req.json)"; "(Req.view-json j#101)"; "(Req.Assoc kvs#101)";
        "(Req.member? \"num\" kvs#101)"; "((Req.String s#101) (Ok s#101))"; "(Json_error \"expected string\")"; "(Ok 0)" ];
    Run.fails (fun () -> Run.contains dec "Yojson");
    let items, ds = Nl.Derive.sig_items (read1 "(type (t a) (derive of-req-json))") in
    Run.eq ds [];
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))";
        "(val t-of-req-json : (-> (-> Req.json (result a (| (Json_error string)))) Req.json (result (t a) (| (Json_error string)))))" ]);
  Run.register "derive: of-req-json tags go through Req.one-of? and the unknown tag is not echoed" (fun () ->
    let forms, ds = expand_type "(type t (| A (B Req.text)) (derive of-req-json))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    let dec = Nl.Sexp.to_string (List.hd forms) in
    List.iter (Run.contains dec)
      [ "(Req.one-of? s#101 [\"A\" \"B\"])"; "((Some \"A\")"; "((Some \"B\")"; "(_ (Error (Json_error \"t: unknown constructor\")))" ];
    Run.fails (fun () -> Run.contains dec "(^ ");
    Run.fails (fun () -> Run.contains dec "(Req.String \"");
    let forms, _ = expand_type "(type r (record (x : (result int Req.text))) (derive of-req-json))" in
    Run.contains (Nl.Sexp.to_string (List.hd forms)) "(Req.one-of? s#101 [\"Ok\" \"Error\"])");
  Run.register "derive: of-req-json refuses string and char fields" (fun () ->
    let refused src = Run.eq ~show:show_codes (dcodes (snd (expand_type src))) [ "expand/derive-unsupported" ] in
    refused "(type r (record (s : string)) (derive of-req-json))";
    Run.eq ~show:Fun.id (List.hd (msgs "(type r (record (s : string)) (derive of-req-json))")) string_refusal;
    refused "(type r (record (s : (list string))) (derive of-req-json))";
    refused "(type r (record (c : char)) (derive of-req-json))";
    Run.eq ~show:Fun.id (List.hd (msgs "(type r (record (c : char)) (derive of-req-json))"))
      "under `of-req-json` a char field is request text: type it `Req.text` or mark it `(opaque)`";
    refused "(type v (| (V string)) (derive of-req-json))";
    Run.contains (List.hd (msgs "(type v (| (V string)) (derive of-req-json))")) "constructor V is request text: type it `Req.text`";
    refused "(type a (tuple int string) (derive of-req-json))";
    (* (opaque) with a default skips the field; Req.text is the leaf, not refused *)
    let ok src = Run.eq ~show:show_codes (dcodes (snd (expand_type src))) [] in
    ok "(type r (record (s : string (opaque) (default \"\")) (t : Req.text)) (derive of-req-json))";
    Run.eq ~show:show_codes
      (Testlib.codes "(type r (record (s : string (opaque) (default \"\")) (t : Req.text)) (derive of-req-json))") [];
    (* the other derivers still take string fields *)
    ok "(type r (record (s : string)) (derive yojson sexp))");
  Run.register "derive: of-req-json refuses Secret.t, Html.t and Url.t fields" (fun () ->
    let refuse ty why =
      let src = Printf.sprintf "(type r (record (f : %s)) (derive of-req-json))" ty in
      Run.eq ~show:show_codes (dcodes (snd (expand_type src))) [ "expand/derive-unsupported" ];
      Run.contains (List.hd (msgs src)) why
    in
    refuse "Secret.t" "`Secret.t` is never printed, serialised, compared structurally or generated";
    refuse "Html.t" "decode into `Req.text` and build with `Html.of-req`/`Url.of-req?`";
    refuse "(option Url.t)" "decode into `Req.text` and build with `Html.of-req`/`Url.of-req?`";
    (* the yojson deriver gives its own message *)
    Run.contains (List.hd (msgs "(type r (record (f : Html.t)) (derive yojson))")) "decode into `string` and build with `Html.text`");
  Run.register "derive: of-req-json typechecks and emits for records, variants, parameters, Decimal hooks" (fun () ->
    let src =
      "(type inner (record (x : Req.text)) (derive of-req-json))\n\
       (type order (record (qty : Req.text) (n : int) (ok : bool) (f : float) (u : unit) (sub : inner) (px : Decimal.cents)\n\
      \  (tags : (list Req.text)) (o : (option int)) (r : (result int Req.text)) (p : (tuple int Req.text)) (a : (array bool)))\n\
      \  (derive of-req-json))\n\
       (type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive of-req-json))\n\
       (type ints (tree int) (derive of-req-json))\n"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let forms, _ = expand_type "(type lot (record (qty : Decimal.micros) (px : Decimal.ticks)) (derive of-req-json))" in
    let text = Nl.Sexp.to_string (List.hd forms) in
    Run.contains text "(Decimal.micros-of-req-json j-qty#101)";
    Run.contains text "(Decimal.ticks-of-req-json j-px#101)";
    Run.eq ~show:show_codes
      (Testlib.refine_codes "(type lot (record (qty : Decimal.micros) (px : Decimal.ticks) (fee : Decimal.cents) (pl : Decimal.pnl) (b : Decimal.bp)) (derive of-req-json))\n")
      [])

(* a Req.json field is the identity leaf of of-req-json *)
let () =
  Run.register "derive: of-req-json Req.json field is an identity leaf" (fun () ->
    let src = "(type r (record (j : Req.json) (k : (option Req.json)) (l : (list Req.json))) (derive of-req-json))\n(type v (| (V Req.json)) (derive of-req-json))\n" in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [])

(* constructor keys and the Unknown arm *)
let () =
  Run.register "derive: ctor_key parse and expansion" (fun () ->
    let forms, ds = expand_type "(type s (| (Sown (key \"sown\")) (Sprouted int (key \"sprouted\")) (Unknown string)) (derive yojson sexp of-req-json))" in
    (* of-req-json refuses the plain string payload of Unknown (it must be Req.text) *)
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-unsupported" ];
    Run.eq forms [];
    let forms, ds = expand_type "(type s (| (Sown (key \"sown\")) (Pricked-out (key \"pricked_out\")) (Unknown string)) (derive yojson sexp))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    let text = String.concat "\n" (List.map Nl.Sexp.to_string forms) in
    Run.contains text "\"pricked_out\"";
    Run.contains text "(Unknown";
    (match Nl.Derive_util.parse_type_form (read1 "(type s (| (Sown (key \"sown\")) (Sprouted int (key \"f\")) Plain) (derive yojson))") with
     | Ok ([ ti ], _) ->
         Run.eq ~show:(String.concat ",") (List.map (fun (c : Nl.Derive_util.ctor) -> Option.value c.ckey ~default:"-") ti.ctors) [ "sown"; "f"; "-" ];
         Run.eq (List.map (fun (c : Nl.Derive_util.ctor) -> List.length c.cargs) ti.ctors) [ 0; 1; 0 ]
     | _ -> failwith "parse"));
  Run.register "derive: key_dup_refused" (fun () ->
    let _, ds = expand_type "(type s (| (A (key \"x\")) (B (key \"x\"))) (derive yojson))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-key-dup" ];
    (* a key equal to another constructor's unkeyed name *)
    let _, ds = expand_type "(type s (| (A (key \"B\")) B) (derive sexp))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-key-dup" ];
    Run.eq ~show:show_codes (dcodes (snd (expand_type "(type s (| (A (key \"b\")) B) (derive sexp))"))) [];
    (* the Unknown arm has no tag of its own *)
    Run.eq ~show:show_codes (dcodes (snd (expand_type "(type s (| (A (key \"Unknown\")) (Unknown string)) (derive sexp))"))) []);
  Run.register "derive: keyed variants typecheck, emit and run (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    List.iter
      (fun (name, n) ->
        let file = Filename.concat root ("nl/tests/unit/prelude/" ^ name ^ ".nl") in
        let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        let out = In_channel.input_all o and err = In_channel.input_all e in
        let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
        if code <> 0 then failwith (Printf.sprintf "nl test %s exited %d:\n%s%s" name code out err);
        Run.contains out (Printf.sprintf {|"passed":%d|} n);
        Run.contains out {|"failed":0|})
      [ ("derive-keys", 7); ("derive-keys-unknown", 14); ("derive-keys-req", 5); ("derive-keys-plain", 3) ])

(* a key is refused where no codec deriver reads it *)
let () =
  let refused = "(key ..) is a wire tag: only a variant deriving yojson/sexp/of-req-json/to-req-json/route-params/sql-conflict uses it" in
  let msgs src = List.map (fun (d : Nl.Diag.t) -> (d.code, d.message)) (List.filter Nl.Diag.is_error (Testlib.diags src)) in
  let one src msg = Run.eq ~show:(fun l -> String.concat ";" (List.map (fun (c, m) -> c ^ ": " ^ m) l)) (List.sort_uniq compare (msgs src)) [ ("parse/bad-form", msg) ] in
  Run.register "derive: key_refused_without_codec" (fun () ->
    one "(type s (| (A (key \"a\")) B) (derive show eq))" refused;
    one "(type s (| (A (key \"a\")) B))" refused;
    one "(type s (| A B) (and t (| (C (key \"c\")) D)))" refused;
    Run.eq ~show:show_codes (Testlib.codes "(type s (| (A (key \"a\")) B) (derive show yojson))") [];
    Run.eq ~show:show_codes (Testlib.codes "(type s (| (A (key \"a\")) B) (derive sexp))") [];
    Run.eq ~show:show_codes (Testlib.codes "(type s (| (A (key \"a\")) B) (derive of-req-json))") [];
    (* a sig variant *)
    one "(sig S (type t (| (A (key \"a\")) B)))" refused;
    (* a .nli type item *)
    (match Nl.Nli.parse ~file:"x.nli" "(type t (| (A (key \"a\")) B))" with
     | Error ds -> Run.eq ~show:show_codes (dcodes ds) [ "parse/bad-form" ]; Run.eq (List.hd ds).message refused
     | Ok _ -> failwith "nli key accepted"));
  Run.register "derive: key_on_unknown_arm_refused, key_empty_refused" (fun () ->
    one "(type s (| A (Unknown string (key \"u\"))) (derive yojson))" "the Unknown arm carries the wire tag itself";
    one "(type s (| A (Unknown Req.text (key \"u\"))) (derive of-req-json))" "the Unknown arm carries the wire tag itself";
    (* (Unknown int) is ordinary, so a key on it is fine *)
    Run.eq ~show:show_codes (Testlib.codes "(type s (| A (Unknown int (key \"u\"))) (derive yojson))") [];
    one "(type s (| (A (key \"\")) B) (derive yojson))" "(key \"\") is empty: a wire tag is a non-empty string");
  Run.register "derive: key_dup reported once, messages clipped" (fun () ->
    let _, ds = expand_type "(type s (| (A (key \"x\")) (B (key \"x\"))) (derive yojson sexp))" in
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-key-dup" ];
    let tag = String.make 120 'k' in
    let _, ds = expand_type (Printf.sprintf "(type s (| (A (key \"%s\")) (B (key \"%s\"))) (derive sexp))" tag tag) in
    List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 then failwith d.message) ds;
    Run.eq ~show:show_codes (dcodes ds) [ "expand/derive-key-dup" ])

(* a phantom-only prelude type's hook takes no argument printer, and
   the time refusal rows *)
let () =
  let has hay s = try ignore (Str.search_forward (Str.regexp_string s) hay 0); true with Not_found -> false in
  Run.register "derive: phantom_prelude drops the zone argument" (fun () ->
    let forms, ds = expand_type "(type v (record (w : (Datetime.t Tz.utc)) (z : (Tz.t Tz.zoned))) (derive show))" in
    Run.eq ~show:show_codes (dcodes ds) [];
    let text = String.concat "\n" (List.map Nl.Sexp.to_string forms) in
    Run.contains text "Datetime.pp-t";
    Run.contains text "Tz.pp-t";
    List.iter (fun s -> if has text s then failwith ("unexpected " ^ s ^ " in " ^ text)) [ "pp-utc"; "pp-zoned" ];
    let forms, _ = expand_type "(type q (record (w : (Datetime.t Tz.local))) (derive eq compare hash))" in
    let text = String.concat "\n" (List.map Nl.Sexp.to_string forms) in
    List.iter (Run.contains text) [ "Datetime.equal-t"; "Datetime.compare-t"; "Datetime.hash-fold-t" ];
    if has text "local" then failwith text);
  Run.register "derive: time provenance rows" (fun () ->
    let reason d ty = Nl.Derive_util.provenance_reason ~deriver:d (if String.contains ty '(' then read1 ty else Nl.Derive_util.atom ty) in
    Run.eq (reason "yojson" "(Datetime.t Tz.utc)") (Some "a view is not data: store the instant and the zone name");
    Run.eq (reason "show" "(Datetime.t Tz.utc)") None;
    Run.eq (reason "eq" "(Datetime.t z)") None;
    Run.eq (reason "eq" "(option (Tz.t Tz.zoned))") (Some "store the zone name");
    Run.eq (reason "show" "(Tz.t Tz.zoned)") None;
    List.iter
      (fun d -> Run.eq (reason d "Eio.Mono.stamp") (Some "a monotonic stamp is process-local"))
      Nl.Derive_util.deriver_names;
    Run.eq (reason "yojson" "Instant.t") None)

(* (derive to-req-json), the both-target encoder, the inverse of of-req-json *)
let () =
  let msgs src = List.map (fun (x : Nl.Diag.t) -> x.message) (snd (expand_type src)) in
  let todo_src =
    "(type todo-item (record (title : Req.text) (n : int) (done : bool) (due : Date.t) (owner : Req.text (key \"session.user\"))) (derive to-req-json))"
  in
  let reply_src = "(type reply (| (Todos (list todo-item)) (Created int) (Done int) Stale (Error Req.text Req.text)) (derive to-req-json))" in
  Run.register "derive: to-req-json golden, a record with a keyed field" (fun () ->
    let forms, ds = expand_type todo_src in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:Fun.id (String.concat "\n" (List.map Nl.Sexp.to_string forms)) {|(fn todo-item-to-req-json ((v#101 : todo-item)) : Req.json-out (Req.json-object [(tuple "title" (Req.json-text (. v#101 title))) (tuple "n" (Req.json-int (. v#101 n))) (tuple "done" (Req.json-bool (. v#101 done))) (tuple "due" (Date.t-to-req-json (. v#101 due))) (tuple "session.user" (Req.json-text (. v#101 owner)))]))|});
  Run.register "derive: to-req-json golden, the reply variant" (fun () ->
    let forms, ds = expand_type reply_src in
    Run.eq ~show:show_codes (dcodes ds) [];
    Run.eq ~show:Fun.id (String.concat "\n" (List.map Nl.Sexp.to_string forms)) {|(fn reply-to-req-json ((v#101 : reply)) : Req.json-out (match v#101 ((Todos x0#101) (Req.json-array [(Req.json-string "Todos") ((lambda ((x#101 : (list todo-item))) (Req.json-array (List.map todo-item-to-req-json x#101))) x0#101)])) ((Created x0#101) (Req.json-array [(Req.json-string "Created") (Req.json-int x0#101)])) ((Done x0#101) (Req.json-array [(Req.json-string "Done") (Req.json-int x0#101)])) (Stale (Req.json-array [(Req.json-string "Stale")])) ((Error x0#101 x1#101) (Req.json-array [(Req.json-string "Error") (Req.json-text x0#101) (Req.json-text x1#101)]))))|});
  Run.register "derive: to-req-json is encoder-only, typed Req.json-out" (fun () ->
    let items, ds = Nl.Derive.sig_items (read1 "(type (t a) (derive to-req-json))") in
    Run.eq ds [];
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items)
      [ "(type (t a))"; "(val t-to-req-json : (-> (-> a Req.json-out) (t a) Req.json-out))" ];
    let r = "(type r (record (x : Req.text)) (derive to-req-json))\n" in
    (* the result is a fragment; its one exit is request text, which reaches a string only through a gate *)
    Run.eq ~show:show_codes (Testlib.codes (r ^ "(fn f ((v : r)) : string (r-to-req-json v))\n")) [ "type/mismatch" ];
    Run.eq ~show:show_codes (Testlib.codes (r ^ "(fn f ((v : r)) : Req.text (r-to-req-json v))\n")) [ "type/mismatch" ];
    Run.eq ~show:show_codes (Testlib.codes (r ^ "(fn f ((v : r)) : string (Req.json-out-text (r-to-req-json v)))\n")) [ "type/mismatch" ];
    Run.eq ~show:show_codes (Testlib.codes (r ^ "(fn f ((v : r)) : Req.text (Req.json-out-text (r-to-req-json v)))\n")) []);
  (* Req.json-out is minted only by the writers, so a hand-written caller cannot splice
     request text into a document as structure; a forged-structure example does not type-check *)
  Run.register "derive: Req.json-array and json-object take fragments, never Req.text" (fun () ->
    let forged = "(fn f ((t : Req.text)) : Req.json-out (Req.json-array [(Req.json-int 1) t]))\n" in
    Run.eq ~show:show_codes (Testlib.codes forged) [ "type/mismatch" ];
    Run.contains (List.hd (List.map (fun (d : Nl.Diag.t) -> Yojson.Safe.to_string (Nl.Diag.to_json d)) (Testlib.diags forged))) "only from the `Req.json-*` writers";
    Run.eq ~show:show_codes (Testlib.codes "(fn f ((t : Req.text)) : Req.json-out (Req.json-object [(tuple \"admin\" t)]))\n") [ "type/mismatch" ];
    Run.eq ~show:show_codes (Testlib.codes "(fn f ((s : string)) : Req.json-out (Req.json-array [s]))\n") [ "type/mismatch" ];
    (* the honest spellings: quote the text, write the tree back, exit as request text *)
    Run.eq ~show:show_codes
      (Testlib.codes
         "(fn f ((t : Req.text) (j : Req.json)) : Req.text\n\
         \  (Req.json-out-text (Req.json-array [(Req.json-int 1) (Req.json-text t) (Req.json-of-tree j)\n\
         \    (Req.json-object [(tuple \"k\" Req.json-null)])])))\n")
      []);
  (* duplicate record wire keys read back differently on the two targets *)
  Run.register "derive: duplicate record wire keys are refused under every serial deriver" (fun () ->
    List.iter
      (fun d ->
        let src = Printf.sprintf "(type r (record (a : int (key \"b\")) (b : int)) (derive %s))" d in
        Run.eq ~show:show_codes (dcodes (snd (expand_type src))) [ "expand/derive-key-dup" ];
        Run.eq ~show:Fun.id (List.hd (msgs src)) "fields a and b of r have the same wire key \"b\"")
      [ "to-req-json"; "of-req-json"; "yojson"; "sexp" ];
    (* an opaque field is neither written nor read, so its name collides with nothing *)
    Run.eq ~show:show_codes
      (dcodes (snd (expand_type "(type r (record (a : int (key \"b\")) (b : int (opaque) (default 0))) (derive to-req-json of-req-json))")))
      []);
  Run.register "derive: to-req-json refuses string and char like of-req-json" (fun () ->
    let refused src = Run.eq ~show:show_codes (dcodes (snd (expand_type src))) [ "expand/derive-unsupported" ] in
    refused "(type r (record (s : string)) (derive to-req-json))";
    Run.eq ~show:Fun.id (List.hd (msgs "(type r (record (s : string)) (derive to-req-json))"))
      "under `to-req-json` a string field is request text: type it `Req.text` or mark it `(opaque)`";
    refused "(type r (record (s : (option string))) (derive to-req-json))";
    refused "(type r (record (c : char)) (derive to-req-json))";
    refused "(type v (| (V string)) (derive to-req-json))";
    Run.contains (List.hd (msgs "(type v (| (V string)) (derive to-req-json))")) "constructor V is request text: type it `Req.text`";
    refused "(type a (tuple int string) (derive to-req-json))";
    List.iter (fun t -> refused (Printf.sprintf "(type r (record (f : %s)) (derive to-req-json))" t)) [ "Secret.t"; "Html.t"; "Url.t"; "Idem.key"; "(Tz.t Tz.zoned)"; "Digest.t" ];
    Run.contains (List.hd (msgs "(type r (record (f : Html.t)) (derive to-req-json))")) "no to-req-json hook";
    (* an opaque field is skipped and needs no default (only a decoder reads one) *)
    Run.eq ~show:show_codes (dcodes (snd (expand_type "(type r (record (s : string (opaque)) (t : Req.text)) (derive to-req-json))"))) []);
  Run.register "derive: to-req-json typechecks and emits for records, variants, parameters and the prelude hooks" (fun () ->
    let src =
      "(type inner (record (x : Req.text)) (derive to-req-json))\n\
       (type order (record (qty : Req.text) (n : int) (ok : bool) (f : float) (u : unit) (sub : inner) (px : Decimal.cents)\n\
      \  (tags : (list Req.text)) (o : (option int)) (r : (result int Req.text)) (p : (tuple int Req.text)) (a : (array bool))\n\
      \  (j : Req.json) (at : Instant.t) (d : Duration.t) (day : Date.t) (w : Date.weekday) (b : Decimal.bp))\n\
      \  (derive to-req-json))\n\
       (type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive to-req-json))\n\
       (type ints (tree int) (derive to-req-json))\n\
       (type st (| (A (key \"a\")) (B int (key \"b\")) (Unknown Req.text)) (derive to-req-json))\n"
    in
    Run.eq ~show:show_codes (Testlib.codes src) [];
    Run.eq ~show:show_codes (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let a = Nl.Driver.analyse ~send:false ~file:"t.nl" src in
    Run.eq a.trust.provenance 0);
  Run.register "derive: to-req-json melange emission" (fun () ->
    let src =
      "(type status (| (Open (key \"open\")) Closed) (derive to-req-json))\n\
       (type pt (record (x : Req.text) (n : (option int)) (s : status)) (derive to-req-json))\n"
    in
    match Nl.Driver.check_and_emit ~target:Nl.Target.Melange ~file:"m.nl" src with
    | _, Error () -> failwith "melange emit"
    | _, Ok o -> Run.eq ~show:Fun.id o.ml {|type status = Open | Closed

let status_to_req_json (v__1 : status) : string =
  match v__1 with
  | Open -> Nl_rt.Json_write.string "open"
  | Closed -> Nl_rt.Json_write.string "Closed"

type pt = { x : string; n : int option; s : status }

let pt_to_req_json (v__2 : pt) : string =
  Nl_rt.Json_write.obj
    (let t1 = ("x", Nl_rt.Json_write.string v__2.x) in
     let t2 =
       ( "n",
         (fun x__2 ->
           match x__2 with
           | None -> Nl_rt.Json_write.null
           | Some y__2 -> Nl_rt.Json_write.int y__2)
           v__2.n )
     in
     let t3 = ("s", status_to_req_json v__2.s) in
     [ t1; t2; t3 ])
|});
  Run.register "derive: to-req-json and of-req-json round trip (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/to-req-json.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":12|};
    Run.contains out {|"failed":0|});
  (* the native half of the cross-target vector (the melange half is test_target.ml's
     "mel: to-req-json cross-target vector", over the same texts) *)
  Run.register "derive: to-req-json cross-target vector, native encodings (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/to-req-json-xtarget.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":6|};
    Run.contains out {|"failed":0|})
