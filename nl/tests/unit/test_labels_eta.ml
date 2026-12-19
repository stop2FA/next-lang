(* Edge cases of labelled parameters, one per test: eta forms, staging, macro templates and argument
   order. The compiled checks are in test_module_emit ("module: labels shapes build under
   --runtime-checks"). *)

let show = String.concat ","
let emit ?(runtime_checks = false) s =
  match Nl.Emit_file.file ~runtime_checks (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o
  | Error ds -> failwith (Nl.Diag.code (List.hd ds) ^ ": " ^ (List.hd ds).message)
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)
let count hay needle =
  let rec go i n = match Str.search_forward (Str.regexp_string needle) hay i with j -> go (j + 1) (n + 1) | exception Not_found -> n in
  go 0 0
let codes_eq src want = Run.eq ~show (Testlib.codes src) want
let errors src = List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) (List.filter Nl.Diag.is_error (Testlib.diags src))
let nontotal src = List.filter (fun m -> not (String.starts_with ~prefix:"total/" m)) (errors src)

let fn_body name (f : Nl.Tast.file) =
  match List.find_map (function Nl.Tast.TFn fs -> List.find_opt (fun (fn : Nl.Tast.fn) -> fn.name = name) fs | _ -> None) f.tops with
  | Some fn -> fn.body
  | None -> failwith ("no fn " ^ name)

let rec subexprs (e : Nl.Tast.expr) = e :: List.concat_map subexprs (Nl.Total.children e)

let rec shape (e : Nl.Tast.expr) =
  match e.e with
  | Omit -> "Omit"
  | Lit (LInt n) -> string_of_int n
  | Var { ml; _ } -> ml
  | Ctor { ml; args; _ } -> "(" ^ String.concat " " (ml :: List.map shape args) ^ ")"
  | App (f, xs) -> "(app " ^ String.concat " " (shape f :: List.map shape xs) ^ ")"
  | Lambda (ps, b) -> "(lambda (" ^ String.concat " " (List.map fst ps) ^ ") " ^ shape b ^ ")"
  | Let (bs, b) -> "(let (" ^ String.concat " " (List.map (function Nl.Tast.PVar n, x -> "(" ^ n ^ " " ^ shape x ^ ")" | _, _ -> "(_)") bs) ^ ") " ^ shape b ^ ")"
  | _ -> "?"

(* the expression bound to the local [v] by a [let] in fn [fn] *)
let bound ?(fn = "u") v src =
  let b = fn_body fn (Testlib.tast_file ~name:"t" src) in
  match
    List.find_map
      (fun (e : Nl.Tast.expr) ->
        match e.e with Let (bs, _) -> List.find_map (function Nl.Tast.PVar n, (x : Nl.Tast.expr) when n = v -> Some x | _ -> None) bs | _ -> None)
      (subexprs b)
  with
  | Some x -> x
  | None -> failwith ("no let of " ^ v)

(* [src] as [t.nl] in a fresh directory holding [l.nli] *)
let with_nli nli src =
  let d = Testlib.temp_dir "nl-labels-nli" "" in
  Out_channel.with_open_bin (Filename.concat d "l.nli") (fun oc -> output_string oc nli);
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

let nli_emit nli src =
  match with_nli nli src with
  | Some f, [] -> (match Nl.Emit_file.file ~runtime_checks:true f with Ok o -> o.ml | Error _ -> failwith "emit")
  | _, ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds))

(* A labelled function that runs an effect before it returns a closure. *)
let stage =
  "(fn stage ((~c : (ref int)) (~x : int)) : (-> int int)\n  (do (set! c (+ (deref c) 1)) (lambda ((z : int)) (+ x z))))\n"

let init () =
  (* ---------- only compiler eta lambdas contract ---------- *)
  Run.register "labels: a user lambda over a labelled call is not contracted" (fun () ->
    let src =
      "(fn pair2 ((~k : int) (z : a)) : (tuple a int) (tuple z k))\n\
       (val g : (-> a (tuple a int)) (lambda (z) (pair2 ~k:1 z)))\n\
       (fn u (()) : int (let (((tuple s _) (g \"s\")) ((tuple n _) (g 1))) (+ n (String.length s))))\n"
    in
    codes_eq src [];
    let o = emit src in
    (* a fun is a value: OCaml generalises g as nl does *)
    contains o.ml "let g : 'a -> 'a * int = fun z -> pair2 ~k:1 z");

  Run.register "labels: a user lambda over a staged callee runs it per call" (fun () ->
    let src =
      stage
      ^ "(fn mk ((c : (ref int)) (a : int)) : (-> int int)\n  (lambda ((z : int)) (stage ~c ~x:a z)))\n\
         (fn count () : int\n  (let ((c (ref 0)) (k (mk c 1)) (_ (k 2)) (_ (k 3))) (deref c)))\n"
    in
    codes_eq src [];
    contains (emit src).ml "fun z -> stage ~c ~x:a z");

  Run.register "labels: compiler eta forms still contract" (fun () ->
    let o = emit "(fn f ((~x : int) (y : int)) : int (+ x y))\n(fn u () : (-> (~x : int) int) (f 1))\n" in
    contains o.ml "= f 1";
    lacks o.ml "fun";
    let o = emit "(fn h2 ((~p : int) (?o : int) (a : int) (b : int)) : int (+ p (+ a b)))\n(fn u () : (-> (~p : int) int int) (h2 5))\n" in
    contains o.ml "= h2 5";
    lacks o.ml "fun";
    (* the eta parameters are compiler names: no nl identifier can spell them *)
    let b = fn_body "u" (Testlib.tast_file ~name:"t" "(fn f ((~x : int) (y : int)) : int (+ x y))\n(fn u () : (-> (~x : int) int) (f 1))\n") in
    match b.e with
    | Lambda (ps, _) -> if not (Nl.Tast.is_eta_lambda ps) then failwith ("not an eta lambda: " ^ shape b)
    | _ -> failwith ("eta shape: " ^ shape b));

  (* ---------- eta abstracts up to the last consumed parameter ---------- *)
  Run.register "labels: eta keeps trailing parameters in the result" (fun () ->
    let src = stage ^ "(fn u () : int\n  (let ((c (ref 0)) (g (stage ~x:1)) (h (g ~c)) (_ (h 2)) (_ (h 3))) (deref c)))\n" in
    codes_eq src [];
    let g = bound "g" src in
    (* OCaml: stage ~x:1 is fun ~c -> stage ~c ~x:1, of type c:int ref -> int -> int *)
    Run.eq ~show:Fun.id (shape g) "(lambda (c$) (app stage c$ 1))";
    Run.eq ~show:Fun.id (Nl.Ty.to_string g.ty) "(-> (~c : (ref int)) int int)";
    (match g.e with
    | Lambda (_, call) -> Run.eq ~show:Fun.id (Nl.Ty.to_string call.ty) "(-> int int)"
    | _ -> failwith "not a lambda");
    contains (emit src).ml "let g = stage ~x:1 in");

  Run.register "labels: a supplied non-atom is bound once before the eta" (fun () ->
    (* f : x:A -> y:B -> C -> r; OCaml's [let g = f ~y:(e ())] runs e once and has type x:A -> C -> r *)
    let src =
      "(fn f ((~x : int) (~y : int) (z : int)) : int (+ x (+ y z)))\n(fn e ((n : int)) : int (+ n 1))\n\
       (fn u ((n : int)) : int (let ((g (f ~y:(e n)))) (g ~x:1 2)))\n"
    in
    codes_eq src [];
    let g = bound "g" src in
    Run.eq ~show:Fun.id (shape g) "(let ((arg1 (app e n))) (lambda (x$) (app f x$ arg1)))";
    Run.eq ~show:Fun.id (Nl.Ty.to_string g.ty) "(-> (~x : int) int int)";
    let ml = (emit src).ml in
    contains ml "let arg1 = e n in";
    contains ml "f ~y:arg1\n");

  (* ---------- runtime checks keep the compiler eta contractible ---------- *)
  Run.register "labels: --runtime-checks hoists a supplied-argument check out of the eta" (fun () ->
    let ml =
      nli_emit "(val m : (-> (~x : int) (?o : int) (~y : {v : int | (> v 0)}) int))\n"
        "(import L (ocaml \"l.nli\"))\n(fn p (()) : (-> (~x : int) (?o : int) int) (L.m ~y:1))\n"
    in
    lacks ml "fun ~x ?o";
    contains ml "Nl_rt.check";
    contains ml "L.m ~y:1");

  Run.register "labels: a check naming an abstracted parameter stays inside, warning 16 silenced" (fun () ->
    let ml =
      nli_emit "(val n : (-> (~x : int) (?o : int) (~y : {v : int | (> v x)}) int))\n(val r : (-> (~x : int) (?o : int) (~y : int) {v : int | (> v 0)}))\n"
        "(import L (ocaml \"l.nli\"))\n(fn p (()) : (-> (~x : int) (?o : int) int) (L.n ~y:1))\n(fn q (()) : (-> (~x : int) (?o : int) int) (L.r ~y:1))\n"
    in
    contains ml "[@warning \"-16\"]";
    contains ml "(1 > x)";
    if count ml "[@warning \"-16\"]" <> 2 then failwith ("expected two silenced etas:\n" ^ ml));

  (* ---------- letrec members are labelled arrows while their bodies are typed ---------- *)
  Run.register "labels: recursive letrec calls see the member's labels" (fun () ->
    let reorder =
      "(fn u ((l : (list int))) : int\n  (letrec ((go ((~a : (list int)) (~b : (list int))) (match a ([] 0) ((:: _ t) (go ~b:t ~a:b)))))\n    (go ~a:l ~b:l)))\n"
    and into_opt =
      "(fn u ((l : (list int))) : int\n  (letrec ((go ((?a : int) (xs : (list int))) (match xs ([] (match a (None 0) ((Some k) k))) ((:: _ t) (go ~a:1 t)))))\n    (go l)))\n"
    and unit_first =
      "(fn u ((l : (list int))) : int\n  (letrec ((go ((~a : (list int)) ()) (match a ([] 0) ((:: _ t) (+ 1 (go () ~a:t))))))\n    (go ~a:l ())))\n"
    in
    List.iter (fun src -> Run.eq ~show (errors src) []) [ reorder; into_opt; unit_first ];
    contains (emit reorder).ml "go ~a:b ~b:t";
    contains (emit into_opt).ml "go ~a:1 t";
    contains (emit unit_first).ml "go ~a:t ()");

  (* ---------- label tokens in macro templates ---------- *)
  Run.register "labels: labelled parameters in a macro template" (fun () ->
    let src =
      "(defmacro mkf\n  :usage \"(mkf name)\"\n  ((_ name:ident) (fn name ((~k : int) (x : int)) : int (+ k x))))\n(mkf f)\n(fn g1 () : int (f ~k:1 0))\n"
    in
    Run.eq ~show (errors src) [];
    contains (emit src).ml "f ~k:1 0");

  Run.register "labels: call labels, puns and lambda labels in a macro template" (fun () ->
    let src =
      "(fn add ((~by : int) (x : int)) : int (+ x by))\n\
       (defmacro addby :usage \"(addby n x)\" ((_ n x) (add ~by:n x)))\n\
       (defmacro addpun :usage \"(addpun by x)\" ((_ by:ident x) (add ~by x)))\n\
       (defmacro mklam :usage \"(mklam e)\" ((_ e) (lambda ((~by : int)) (+ by e))))\n\
       (fn q ((n : int)) : int (addby n 1))\n(fn q2 ((by : int)) : int (addpun by 1))\n(fn q3 ((n : int)) : int ((mklam n) ~by:1))\n\
       (fn q4 ((m : int)) : int (addpun m 1))\n"
    in
    Run.eq ~show (errors src) [];
    let ml = (emit src).ml in
    contains ml "add ~by:n 1";
    contains ml "add ~by 1";
    (* a pun of a pattern variable labels the argument it stands for *)
    contains ml "add ~by:m 1";
    contains ml "fun ~by");

  Run.register "labels: a template call (f ~a:1 ?b) and a template fn with label parameters" (fun () ->
    let src =
      "(fn f ((~a : int) (?b : int) ()) : int (+ a (match b ((Some v) v) (None 0))))\n\
       (defmacro callf :usage \"(callf b)\" ((_ b:ident) (f ~a:1 ?b ())))\n\
       (defmacro defh :usage \"(defh)\" ((_) (fn h ((~a : int) (?b : int) ()) : int (+ a (match b ((Some v) v) (None 0))))))\n\
       (defh)\n\
       (fn u ((b : (option int))) : int (+ (callf b) (h ~a:2 ?b ())))\n"
    in
    Run.eq ~show (errors src) [];
    let ml = (emit src).ml in
    contains ml "f ~a:1 ?b ()";
    contains ml "h ~a:2 ?b ()";
    contains ml "let h ~a:(a__1 : int) ?b:(b__1 : int option) () : int");

  Run.register "labels: a letrec binding list repeated with ... expands" (fun () ->
    let recs =
      "(defmacro recs\n  :usage \"(recs ((name params body) ...) e)\"\n  ((_ ((name params body) ...) e) (letrec ((name params body) ...) e)))\n"
    in
    (* int recursion is not provably total; only expansion and typing matter for this case *)
    let ints =
      recs ^ "(fn u ((n : int)) : int\n  (recs ((f ((k : int)) (if (<= k 0) 0 (g (- k 1)))) (g ((k : int)) (if (<= k 0) 1 (f (- k 1))))) (f n)))\n"
    in
    Run.eq ~show (nontotal ints) [];
    (* structural recursion: total, so the emitted mutually recursive group is visible *)
    let lists =
      recs ^ "(fn u ((l : (list int))) : int\n  (recs ((f ((xs : (list int))) (match xs ([] 0) ((:: _ t) (g t)))) (g ((xs : (list int))) (match xs ([] 1) ((:: _ t) (f t))))) (f l)))\n"
    in
    Run.eq ~show (errors lists) [];
    let ml = (emit lists).ml in
    contains ml "let rec f";
    contains ml "and g";
    (* a labelled parameter inside a repeated binding stays a parameter *)
    let lab =
      recs ^ "(fn u ((l : (list int))) : int\n  (recs ((f ((xs : (list int))) (match xs ([] 0) ((:: _ t) (g ~k:t)))) (g ((~k : (list int))) (match k ([] 1) ((:: _ t) (f t))))) (f l)))\n"
    in
    Run.eq ~show (errors lab) [];
    contains (emit lab).ml "and g ~k");

  (* ---------- argument ordering and macro-introduced optionals ---------- *)
  Run.register "labels: a lambda argument is trivial for argument ordering (11 §2)" (fun () ->
    let src =
      "(fn f ((~x : int) (~k : (-> int int))) : int (k x))\n(fn g ((n : int)) : int (+ n 1))\n\
       (fn u ((n : int)) : int (f ~k:(lambda ((z : int)) (+ z n)) ~x:(g n)))\n"
    in
    codes_eq src [];
    Run.eq ~show:Fun.id (shape (fn_body "u" (Testlib.tast_file ~name:"t" src))) "(app f (app g n) (lambda (z) (app + z n)))")
;
  Run.register "labels: a macro-introduced defaulted optional in the VC (one sdefaults key)" (fun () ->
    let defk d =
      "(defmacro defk :usage \"(defk)\"\n  ((_) (fn k ((?n : {n : int | (> n 0)} = " ^ d ^ ") (x : int)) : int (/ x n))))\n(defk)\n"
    in
    Run.eq ~show (Testlib.refine_codes (defk "3" ^ "(fn u1 () : int (k 1))\n(fn u2 () : int (k ~n:2 1))\n")) [];
    let ds = List.filter Nl.Diag.is_error (Testlib.refine_diags (defk "0" ^ "(fn u4 () : int (k ~n:0 1))\n")) in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "refine/postcondition"; "refine/precondition" ];
    contains (List.hd ds).message "the default of `?n` of `k`")

