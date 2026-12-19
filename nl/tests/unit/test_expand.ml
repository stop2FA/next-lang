let expand s =
  let r = Nl.Reader.read_string ~file:"t" s in
  Nl.Expand.expand_program ~file:"t.nl" ~known_globals:["print-pos"; "f"; "g"; "find"; "use"] ~module_name:"T" r.tops
let out r = String.concat "\n" (List.map (fun t -> Nl.Sexp.to_string t.Nl.Sexp.form) r.Nl.Expand.tops)
let codes r = List.map Nl.Diag.code r.Nl.Expand.diags
let init () =
  Run.register "expand: when (prelude)" (fun () ->
    let r = expand "(fn f ((n : int)) : unit (when (> n 0) (print-pos n) (f n)))" in
    Run.eq (codes r) [];
    Run.eq (out r) "(fn f ((n : int)) : unit (if#1 (> n 0) (do#1 (print-pos n) (f n)) ()))");
  Run.register "expand: -> threading" (fun () ->
    Run.eq (out (expand "(val x : int (-> n (+ 1) (* 2)))")) "(val x : int (* (+ n 1) 2))");
  Run.register "expand: swap! hygiene" (fun () ->
    let r = expand "(defmacro swap! :usage \"(swap! a b)\" ((_ a b) (let ((tmp (deref a))) (do (set! a (deref b)) (set! b tmp)))))\n(val v : unit (let ((tmp (ref 1)) (other (ref 2))) (swap! tmp other)))" in
    Run.eq (codes r) [];
    Run.eq (out r) "(val v : unit (let ((tmp (ref 1)) (other (ref 2))) (let#1 ((tmp#1 (deref#1 tmp))) (do#1 (set!#1 tmp (deref#1 other)) (set!#1 other tmp#1)))))");
  Run.register "expand: aif cannot capture" (fun () ->
    let r = expand "(defmacro aif :usage \"(aif c t e)\" ((_ c then else) (let ((it c)) (if it then else))))\n(val v : int (aif (find 1) (use it) 0))" in
    Run.eq (out r) "(val v : int (let#1 ((it#1 (find 1))) (if#1 it#1 (use it) 0)))");
  Run.register "expand: splice at top level" (fun () ->
    let r = expand "(defmacro two :usage \"(two a b)\" ((_ a b) (splice (val a : int 1) (val b : int 2))))\n(two x y)" in
    Run.eq (List.length r.tops) 2);
  Run.register "expand: bad shape message" (fun () ->
    let r = expand "(defmacro m :usage \"(m x)\" ((_ x:ident) x))\n(val v : int (m (f 1)))" in
    Run.eq (codes r) ["expand/bad-shape"];
    Run.eq (List.hd r.diags).message "argument 1 of `m`: expected :ident, found (f 1)");
  Run.register "expand: limit" (fun () ->
    let r = expand "(defmacro loop :usage \"(loop x)\" ((_ x) (loop x)))\n(val v : int (loop 1))" in
    Run.eq (codes r) ["expand/limit"]);
  Run.register "expand: shadowing prelude macro warns" (fun () ->
    Run.eq (codes (expand "(fn f ((when : int)) : int when)")) ["expand/prelude-shadowed"]);
  Run.register "expand: core form shadowed" (fun () ->
    Run.eq (codes (expand "(val if : int 1)")) ["expand/core-form-shadowed"]);
  Run.register "expand: types are not expanded" (fun () ->
    Run.eq (out (expand "(val f : (-> int int) (lambda (x) x))")) "(val f : (-> int int) (lambda (x) x))");
  Run.register "expand: match guard when is positional" (fun () ->
    Run.eq (out (expand "(fn f ((n : int)) : int (match n (x (when (> x 0)) 1) (_ 0)))"))
      "(fn f ((n : int)) : int (match n (x (when (> x 0)) 1) (_ 0)))");
  Run.register "expand: unexported module macro" (fun () ->
    let r = expand "(module M (sig (val x : int)) (defmacro m :usage \"(m a)\" ((_ a) a)) (val x : int 1))\n(val v : int (M.m 1))" in
    Run.eq (codes r) ["expand/unknown-macro"];
    Run.eq (out (expand "(module M (defmacro m :usage \"(m a)\" ((_ a) a)))\n(val v : int (M.m 1))")) "(module M)\n(val v : int 1)");
  (* the prelude macro set, cond, ->>, fail, defmacro position and the steps limit *)
  Run.register "expand: prelude has exactly the six macros" (fun () ->
    Run.eq (List.map (fun (m : Nl.Macro.t) -> m.name) (Nl.Expand.prelude ()))
      [ "when"; "unless"; "cond"; "->"; "->>"; "fail" ]);
  Run.register "expand: unless, cond, ->>, fail" (fun () ->
    Run.eq ~show:Fun.id (out (expand "(val a : unit (unless c (f 1) (g 2)))")) "(val a : unit (if#1 c () (do#1 (f 1) (g 2))))";
    Run.eq ~show:Fun.id (out (expand "(val a : int (cond ((f 1) 1) ((g 2) 2) (else 3)))")) "(val a : int (if#1 (f 1) 1 (if#2 (g 2) 2 3)))";
    Run.eq (codes (expand "(val a : int (cond ((f 1) 1)))")) [ "expand/bad-shape" ];
    Run.eq ~show:Fun.id (out (expand "(val a : int (->> xs (List.map f) List.length))")) "(val a : int (List.length (List.map f xs)))";
    Run.eq ~show:Fun.id (out (expand "(val a : int (fail Bad 1 2))")) "(val a : int (Error#1 (Bad 1 2)))";
    Run.eq ~show:Fun.id (out (expand "(val a : int (fail Bad))")) "(val a : int (Error#1 Bad))");
  Run.register "expand: cond else bound locally is not the literal" (fun () ->
    Run.eq (codes (expand "(val a : int (let ((else true)) (cond (else 3))))")) [ "expand/bad-shape" ]);
  Run.register "expand: defmacro position" (fun () ->
    let r = expand "(val a : int (do (defmacro m :usage \"(m)\" ((_) 1)) 2))" in
    Run.eq (codes r) [ "expand/defmacro-position" ]);
  Run.register "expand: loop in tail position hits the steps limit" (fun () ->
    let r = expand "(defmacro loop :usage \"(loop x)\" ((_ x) (loop x)))\n(val v : int (loop 1))" in
    Run.eq (codes r) [ "expand/limit" ];
    Run.contains (List.hd r.diags).message "limit of 100000 expansion steps";
    Run.eq (List.length (List.hd r.diags).secondary) 1);
  Run.register "expand: long tail chain is iteration, not nesting" (fun () ->
    let steps = String.concat " " (List.init 200 (fun _ -> "(+ 1)")) in
    let r = expand ("(val a : int (-> 0 " ^ steps ^ "))") in
    Run.eq (codes r) [];
    Run.eq (List.length r.steps) 201;
    Run.eq (List.for_all (fun (s : Nl.Expand.step) -> s.depth = 1) r.steps) true);
  Run.register "expand: limit chain and form dropped (nested self-expansion)" (fun () ->
    let r = expand "(defmacro nest :usage \"(nest x)\" ((_ x) (g (nest x))))\n(val v : int (nest 1))\n(val w : int 2)" in
    Run.eq (codes r) [ "expand/limit" ];
    let d = List.hd r.diags in
    Run.contains d.message "depth limit of 128";
    Run.eq (List.length d.secondary) 13;
    Run.eq d.primary.path [ 1; 4 ];
    Run.eq (out r) "(val w : int 2)";
    Run.eq (List.length r.macros) 1);
  Run.register "expand: steps limit" (fun () ->
    let r = Nl.Expand.expand_program ~file:"t.nl" ~limits:{ max_depth = 128; max_steps = 2 } ~known_globals:[] ~module_name:"T"
        (Nl.Reader.read_string ~file:"t" "(val a : int (-> x f g h))").tops in
    Run.eq (codes r) [ "expand/limit" ]);
  Run.register "expand: steps, paths and origin" (fun () ->
    let r = expand "(val v : unit (when c (f 1)))" in
    Run.eq (List.map (fun (s : Nl.Expand.step) -> (s.macro, s.path, s.clause, s.depth)) r.steps) [ ("when", [ 0; 4 ], 1, 1) ];
    match (List.hd r.tops).form.node with
    | List (_, [ _; _; _; _; e ]) ->
        Run.eq e.path [ 0; 4 ];
        Run.eq e.origin (Some ("when", [ 0; 4 ]));
        (match e.node with
         | List (_, [ _; c; _; _ ]) -> Run.eq c.path [ 0; 4; 1 ]; Run.eq c.origin None
         | _ -> failwith "shape")
    | _ -> failwith "shape");
  Run.register "expand: top-level definition shadows prelude macro" (fun () ->
    let r = expand "(fn when ((x : int)) : int x)\n(val a : int (when 1))" in
    Run.eq (codes r) [ "expand/prelude-shadowed" ];
    Run.eq (out r) "(fn when ((x : int)) : int x)\n(val a : int (when 1))");
  Run.register "expand: splice elsewhere is bad shape" (fun () ->
    Run.eq (codes (expand "(val a : int (splice 1))")) [ "expand/bad-shape" ]);
  Run.register "expand: spliced tops are re-pathed" (fun () ->
    let r = expand "(defmacro two :usage \"(two a b)\" ((_ a b) (splice (val a : int 1) (val b : int 2))))\n(two x y)\n(val z : int 3)" in
    Run.eq (List.map (fun (t : Nl.Sexp.top) -> t.form.path) r.tops) [ [ 0 ]; [ 1 ]; [ 2 ] ]);
  Run.register "expand: 08 §7 let-result renames err per step" (fun () ->
    let r = expand "(defmacro let-result :usage \"(let-result ((x e)) body)\" ((_ () body) body) ((_ ((x e) rest ...) body) (match e ((Ok x) (let-result (rest ...) body)) ((Error err) (Error err)))))\n(val v : int (let-result ((a (f 1)) (b (g 2))) (Ok (+ a b))))" in
    Run.eq (codes r) [];
    Run.eq ~show:Fun.id (out r) "(val v : int (match#1 (f 1) ((Ok#1 a) (match#2 (g 2) ((Ok#2 b) (Ok (+ a b))) ((Error#2 err#2) (Error#2 err#2)))) ((Error#1 err#1) (Error#1 err#1))))");
  Run.register "expand: 08 §7 machine (nested ellipsis, splice, brackets)" (fun () ->
    let def = "(defmacro machine :usage \"(machine name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)\" :literals (state on ->) ((_ name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...) (splice (type name (| S ...)) (type ev-name (| Ev ...)) (fn step-name ((s : name) (ev : ev-name)) : name (match (tuple s ev) ((tuple S E) T) ... ... (_ s))))))\n" in
    let r = expand (def ^ "(machine light light-event light-step [Timer Fault] (state Red (on Timer -> Green) (on Fault -> Red)) (state Green (on Timer -> Red)))") in
    Run.eq (codes r) [];
    Run.eq ~show:Fun.id (out r) "(type#1 light (|#1 Red Green))\n(type#1 light-event (|#1 Timer Fault))\n(fn#1 light-step ((s#1 :#1 light) (ev#1 :#1 light-event)) :#1 light (match#1 (tuple#1 s#1 ev#1) ((tuple#1 Red Timer) Green) ((tuple#1 Red Fault) Red) ((tuple#1 Green Timer) Red) (_#1 s#1)))";
    let r = expand (def ^ "(machine l e st (Timer) (state Red (on Timer -> Red)))") in
    Run.eq (List.map (fun (d : Nl.Diag.t) -> d.message) r.diags) [ "argument 4 of `machine`: expected [...] list, found (Timer)" ]);
  Run.register "core_walk: binders and pattern vars" (fun () ->
    let sx s = (List.hd (Nl.Reader.read_string ~file:"t" s).tops).form in
    let names l = List.filter_map Nl.Sexp.ident_name l in
    Run.eq (names (Nl.Core_walk.binders (sx "(let ((_tmp 1) ((tuple a (Some b)) e)) x)"))) [ "_tmp"; "a"; "b" ];
    Run.eq (names (Nl.Core_walk.binders (sx "(fn f ((x : int) (y : int)) : int x)"))) [ "f"; "x"; "y" ];
    Run.eq (names (Nl.Core_walk.pattern_vars (sx "(as (:: h _) (: t int))"))) [ "h"; "t" ];
    Run.eq (Nl.Core_walk.slots ~arity:3 "if" 2) Nl.Core_walk.Expr;
    Run.eq (Nl.Core_walk.slots ~arity:4 "val" 3) Nl.Core_walk.Type;
    Run.eq (Nl.Core_walk.slots ~arity:6 "fn" 5) Nl.Core_walk.Opaque;
    Run.eq (Nl.Core_walk.slots ~arity:6 "fn" 6) Nl.Core_walk.Expr);
  Run.register "expand: unexported helper macro resolves at the definition site" (fun () ->
    let r = expand "(module M (sig (macro a)) (defmacro b :usage \"(b x)\" ((_ x) (+ x 1))) (defmacro a :usage \"(a x)\" ((_ x) (b x))))\n(val v : int (M.a 1))" in
    Run.eq (codes r) [];
    Run.eq ~show:Fun.id (out r) "(module M (sig (macro a)))\n(val v : int (+#2 1 1))");
  Run.register "expand: module macro's prelude call ignores a use-site `when`" (fun () ->
    let r = expand "(module M (defmacro w :usage \"(w c)\" ((_ c) (when c (print-pos 1)))))\n(defmacro when :usage \"(when c b)\" ((_ c b) 0))\n(fn g ((x : int)) : int x)\n(val v : unit (M.w true))" in
    Run.eq (codes r) [ "expand/prelude-shadowed" ];
    Run.eq ~show:Fun.id (out r) "(module M)\n(fn g ((x : int)) : int x)\n(val v : unit (if#2 true (do#2 (print-pos#1 1)) ()))");
  Run.register "expand: diag/step/origin paths are source coordinates" (fun () ->
    let r = expand "(defmacro k :usage \"(k a)\" ((_ a) (f a)))\n(val v : int (k 1))" in
    Run.eq (out r) "(val v : int (f#1 1))";
    Run.eq (List.map (fun (s : Nl.Expand.step) -> s.path) r.steps) [ [ 1; 4 ] ];
    match (List.hd r.tops).form.node with
    | List (_, [ _; _; _; _; e ]) -> Run.eq e.path [ 0; 4 ]; Run.eq e.origin (Some ("k", [ 1; 4 ]))
    | _ -> failwith "shape");
  Run.register "expand: steps limit reported once, later forms pass through" (fun () ->
    let r = Nl.Expand.expand_program ~file:"t.nl" ~limits:{ max_depth = 128; max_steps = 2 } ~known_globals:[] ~module_name:"T"
        (Nl.Reader.read_string ~file:"t" "(val a : int (-> x f g h))\n(val b : unit (when c 1))\n(val d : unit (when e 2))").tops in
    Run.eq (codes r) [ "expand/limit" ];
    Run.eq ~show:Fun.id (out r) "(val b : unit (when c 1))\n(val d : unit (when e 2))");
  Run.register "expand: let-bound when suppresses expansion" (fun () ->
    let r = expand "(val a : int (let ((when 1)) (when 2)))" in
    Run.eq (codes r) [ "expand/prelude-shadowed" ];
    Run.eq (out r) "(val a : int (let ((when 1)) (when 2)))");
  Run.register "expand: -> in fn param and return types not expanded" (fun () ->
    let r = expand "(fn h ((k : (-> int int))) : (-> int int) k)" in
    Run.eq (codes r) [];
    Run.eq (out r) "(fn h ((k : (-> int int))) : (-> int int) k)");
  Run.register "expand: macro exported through sig" (fun () ->
    let r = expand "(module M (sig (macro m)) (defmacro m :usage \"(m a)\" ((_ a) a)))\n(val v : int (M.m 1))" in
    Run.eq (codes r) [];
    Run.eq (out r) "(module M (sig (macro m)))\n(val v : int 1)");
  Run.register "expand: user-written top-level splice is bad shape" (fun () ->
    let r = expand "(splice (val a : int 1))" in
    Run.eq (codes r) [ "expand/bad-shape" ];
    Run.eq (r.tops) []);
  Run.register "expand: non-ident head at top level is walked" (fun () ->
    Run.eq (out (expand "((when c f) 1)")) "((if#1 c (do#1 f) ()) 1)")

(* [example] is a core form: never bound, never a macro; its expression is expanded *)
let () =
  Run.register "expand: example is a core form" (fun () ->
    Run.eq (codes (expand "(val example : int 1)")) [ "expand/core-form-shadowed" ];
    Run.eq (codes (expand "(defmacro example :usage \"(example x)\" ((_ x) x))")) [ "expand/core-form-shadowed" ];
    Run.eq (List.mem "example" Nl.Macro.core_forms) true;
    Run.eq (out (expand "(example (when c f))")) "(example (if#1 c (do#1 f) ()))")
