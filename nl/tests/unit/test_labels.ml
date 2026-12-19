(* Labelled and optional parameters: [(~x : T)] on a fn parameter or in the outermost arrow of a
   sig/.nli val type, and the labels a call supplies ([~y], [?x:o], puns). The emitter writes OCaml
   labels; a sig/definition label difference is type/mismatch. Labels are part of arrow types. *)
open Nl.Ast

let prog s = Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" s).tops
let show = String.concat ","
let emit s = match Nl.Emit_file.file (Testlib.tast_file ~name:"t" s) with Ok o -> o | Error ds -> failwith (Nl.Diag.code (List.hd ds) ^ ": " ^ (List.hd ds).message)
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)
let count hay needle =
  let rec go i n = match Str.search_forward (Str.regexp_string needle) hay i with j -> go (j + 1) (n + 1) | exception Not_found -> n in
  go 0 0

let position_msg = "a labelled or optional parameter is allowed only on a `fn`, `lambda` or `letrec` parameter or in an arrow type"
let matches = "(fn matches ((~a : string) (~b : string)) : bool (= a b))\n"

let one_diag ~code ~msg ds =
  match List.filter Nl.Diag.is_error ds with
  | [ (d : Nl.Diag.t) ] ->
      Run.eq ~show:Fun.id d.code code;
      Run.eq ~show:Fun.id d.message msg
  | ds -> failwith (Printf.sprintf "expected one %s, got [%s]" code (show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds)))

(* [src] checked as [t.nl] in a fresh directory holding [l.nli] *)
let with_nli nli src =
  let d = Testlib.temp_dir "nl-labels" "" in
  Out_channel.with_open_bin (Filename.concat d "l.nli") (fun oc -> output_string oc nli);
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

(* every subexpression of a typed tree, preorder *)
let rec subexprs (e : Nl.Tast.expr) = e :: List.concat_map subexprs (Nl.Total.children e)

let fn_body name (f : Nl.Tast.file) =
  match List.find_map (function Nl.Tast.TFn fs -> List.find_opt (fun (fn : Nl.Tast.fn) -> fn.name = name) fs | _ -> None) f.tops with
  | Some fn -> fn.body
  | None -> failwith ("no fn " ^ name)

(* the printed type of the local [v] bound by a [let] in fn [u] *)
let bound_ty ?(fn = "u") v src =
  let b = fn_body fn (Testlib.tast_file ~name:"t" src) in
  match
    List.find_map
      (fun (e : Nl.Tast.expr) ->
        match e.e with Let (bs, _) -> List.find_map (function Nl.Tast.PVar n, (x : Nl.Tast.expr) when n = v -> Some x.ty | _ -> None) bs | _ -> None)
      (subexprs b)
  with
  | Some t -> Nl.Ty.to_string t
  | None -> failwith ("no let of " ^ v)

let init () =
  Run.register "labels: fn parameters parse" (fun () ->
    match prog "(fn f ((~a : int) (b : int)) : int (+ a b))" with
    | [ { t = Fn { params = [ (a, _); (b, _) ]; labels; _ }; _ } ], [] ->
        Run.eq ~show:Fun.id a.name "a";
        Run.eq ~show:Fun.id b.name "b";
        Run.eq labels [ PLabelled "a"; PNone ];
        (* the written arrow keeps the tilde; [arg_name] strips it, [arrow_labels] reads it *)
        (match Nl.Core_parse.val_ty (List.hd (Nl.Reader.read_string ~file:"t" "(-> (~a : int) (b : int) int bool)").tops).form with
        | Ok (TArrow ([ (n1, _); (n2, _); (n3, _) ], _) as t) ->
            Run.eq (n1, n2, n3) (Some "~a", Some "b", None);
            Run.eq (List.map Nl.Ast.arg_name [ n1; n2; n3 ]) [ Some "a"; Some "b"; None ];
            Run.eq (Nl.Ast.arrow_labels t) [ Some "a"; None; None ]
        | _ -> failwith "val_ty shape");
        Run.eq (Nl.Ast.arrow_labels (TName ([], "int", []))) []
    | _ -> failwith "shape");

  Run.register "labels: allowed positions only" (fun () ->
    List.iter
      (fun src ->
        match snd (prog src) with
        | [ d ] ->
            Run.eq ~show:Fun.id d.code "parse/bad-form";
            Run.eq ~show:Fun.id d.message position_msg
        | ds -> failwith (Printf.sprintf "%s: %d diagnostics" src (List.length ds)))
      [ "(measure m ((~l : (list int))) : int 0)";
        "(pred p ((~x : int)) (> x 0))";
        "(lemma l ((~x : int)) (ensures (> x 0)) ())";
        "(measure m ((?x : int)) : int 0)" ];
    (* the .nli form: a labelled arrow at any depth *)
    (match Nl.Nli.parse ~file:"l.nli" "(val g : (-> (-> (~a : int) int) int))" with
    | Ok [ _ ] -> ()
    | _ -> failwith "nli: nested labelled arrow");
    (match Nl.Nli.parse ~file:"l.nli" "(val m : (-> (~a : string) (~b : string) bool))" with
    | Ok [ NVal { ty; _ } ] -> Run.eq (Nl.Ast.arrow_labels ty) [ Some "a"; Some "b" ]
    | _ -> failwith "nli: labelled val");
    (* the label is an OCaml label *)
    match snd (prog "(fn f ((~to-do : int)) : int to-do)") with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "parse/bad-form";
        Run.eq ~show:Fun.id d.message "the label `~to-do` is not an OCaml label: write a lowercase identifier that is not an OCaml keyword"
    | ds -> failwith (Printf.sprintf "label spelling: %d diagnostics" (List.length ds)));

  Run.register "labels: positional nl calls type-check" (fun () ->
    Run.eq ~show (Testlib.codes (matches ^ "(fn g () : bool (matches \"en\" \"en-US\"))\n")) []);

  Run.register "labels: a labelled value is not a value" (fun () ->
    let k = "(fn k ((f : (-> string string bool))) : bool (f \"a\" \"b\"))\n" in
    (* a partial application is typed by OCaml's rules. Labelled, it keeps the
       remaining labels; positional, an argument cannot fill a labelled parameter outside the total
       rule (OCaml: "This argument cannot be applied without label") *)
    Run.eq ~show:Fun.id (bound_ty "v" (matches ^ "(fn u () : int (let ((v (matches ~a:\"a\"))) 0))\n")) "(-> (~b : string) bool)";
    Run.eq ~show (Testlib.codes (matches ^ "(fn u () : int (let ((v (matches ~a:\"a\"))) 0))\n")) [];
    List.iter
      (fun src -> one_diag ~code:"type/arity" ~msg:"matches takes 2 arguments, 1 given; label it" (Testlib.diags (matches ^ src)))
      [ "(fn h ((xs : (list string))) : (list (-> string bool)) (List.map (lambda ((x : string)) (matches x)) xs))\n";
        "(fn h ((xs : (list string))) : (list bool) (List.map (matches \"en\") xs))\n" ];
    (* labels are part of the arrow type, so passing [matches] where an unlabelled
       arrow is expected is a unification mismatch *)
    List.iter
      (fun src -> one_diag ~code:"type/mismatch" ~msg:"`matches` has labels (~a ~b) here and (a b) are expected; wrap it in a `lambda` or write the same labels" (Testlib.diags (matches ^ src)))
      [ "(val h : (-> string string bool) matches)\n"; k ^ "(fn use () : bool (k matches))\n" ];
    Run.eq ~show (Testlib.codes (matches ^ k ^ "(fn use () : bool (k (lambda ((x : string) (y : string)) (matches x y))))\n")) []);

  Run.register "labels: emission" (fun () ->
    let o = emit (matches ^ "(fn g () : bool (matches \"en\" \"en-US\"))\n") in
    contains o.ml "let matches ~(a : string) ~(b : string) : bool =";
    contains o.ml "matches ~a:\"en\" ~b:\"en-US\"";
    let o =
      emit
        "(fn accept ((~source : string) (translated : string)) : bool (= source translated))\n(fn g ((s : string)) : bool (accept (String.trim s) \"x\"))\n"
    in
    contains o.ml "let accept ~(source : string) (translated : string) : bool =";
    contains o.ml "accept ~source:(String.trim s) \"x\"";
    let o = emit ("(sig T (val matches : (-> (~a : string) (~b : string) bool)))\n" ^ matches) in
    contains (Option.get o.mli) "val matches : a:string -> b:string -> bool";
    (* a label whose parameter OCaml spells otherwise keeps the label; a polymorphic recursive fn
       takes the locally abstract form, labelled in its annotation and its [fun] *)
    let o =
      emit
        "(fn len ((~xs : (list a))) : int (match xs ([] 0) ((:: _ t) (+ 1 (len t)))))\n(fn cmp ((~ref : int)) : int ref)\n(fn u () : int (+ (len [1 2]) (cmp -1)))\n"
    in
    contains o.ml "let rec len : type a. xs:a list -> int =";
    contains o.ml "fun ~(xs : a list) ->";
    contains o.ml "len ~xs:t";
    contains o.ml "len ~xs:[ 1; 2 ]";
    contains o.ml "let cmp ~ref:(ref_ : int) : int = ref_";
    contains o.ml "cmp ~ref:(-1)");

  Run.register "labels: imported labelled value" (fun () ->
    match with_nli "(val m : (-> (~a : string) (~b : string) bool))\n" "(import L (ocaml \"l.nli\"))\n(fn f () : bool (L.m \"x\" \"y\"))\n(fn g () : (-> string string bool) L.m)\n" with
    | _, ds -> (
        one_diag ~code:"type/mismatch" ~msg:"`L.m` has labels (~a ~b) here and (a b) are expected; wrap it in a `lambda` or write the same labels" ds;
        match with_nli "(val m : (-> (~a : string) (~b : string) bool))\n" "(import L (ocaml \"l.nli\"))\n(fn f () : bool (L.m \"x\" \"y\"))\n" with
        | Some f, [] -> (
            match Nl.Emit_file.file f with
            | Ok o -> contains o.ml "L.m ~a:\"x\" ~b:\"y\""
            | Error _ -> failwith "emit")
        | _, ds -> failwith (show (List.map Nl.Diag.code ds))));

  Run.register "labels: a label names the parameter for refinements" (fun () ->
    let src call =
      "(sig T (val sub : (-> (~a : int) (~b : {b : int | (<= b a)}) int)) (val use : (-> unit int)))\n"
      ^ "(fn sub ((~a : int) (~b : {b : int | (<= b a)})) : int (- a b))\n" ^ "(fn use ((u : unit)) : int " ^ call ^ ")\n"
    in
    Run.eq ~show (Testlib.refine_codes (src "(sub 1 2)")) [ "refine/precondition" ];
    Run.eq ~show (Testlib.refine_codes (src "(sub 2 1)")) [];
    (* through an .nli: the refined boundary names [a] *)
    let d = Testlib.temp_dir "nl-labels" "" in
    Out_channel.with_open_bin (Filename.concat d "l.nli") (fun oc -> output_string oc "(val sub : (-> (~a : int) (~b : {b : int | (<= b a)}) int))\n");
    let codes call =
      Testlib.refine_codes ~file:(Filename.concat d "t.nl") ("(import L (ocaml \"l.nli\"))\n(fn use () : int " ^ call ^ ")\n")
    in
    Run.eq ~show (codes "(L.sub 1 2)") [ "refine/precondition" ];
    Run.eq ~show (codes "(L.sub 2 1)") []);

  Run.register "labels: recursive and sibling calls keep their labels" (fun () ->
    let o =
      emit "(fn count ((~n : int)) : int (decreases n) (if (<= n 0) 0 (count (- n 1))))\n(fn twice () : int (count 2))\n"
    in
    contains o.ml "let rec count ~(n : int) : int =";
    Run.eq ~show:string_of_int (count o.ml "count ~n:") 2;
    contains o.ml "count ~n:(n - 1)";
    contains o.ml "count ~n:2";
    lacks o.ml "count (";
    lacks o.ml "count 2";
    lacks o.ml "count t");

  Run.register "labels: sig and definition labels must agree" (fun () ->
    one_diag ~code:"type/mismatch"
      ~msg:"`matches` has labels (a b) in the signature and (~a ~b) in its definition; write the same labels in both"
      (Testlib.diags ("(sig T (val matches : (-> string string bool)))\n" ^ matches));
    one_diag ~code:"type/mismatch"
      ~msg:"`matches` has labels (~a ~b) in the signature and (a b) in its definition; write the same labels in both"
      (Testlib.diags
         "(sig T (val matches : (-> (~a : string) (~b : string) bool)))\n(fn matches ((a : string) (b : string)) : bool (= a b))\n");
    one_diag ~code:"type/mismatch"
      ~msg:"`matches` has labels (~b ~a) in the signature and (~a ~b) in its definition; write the same labels in both"
      (Testlib.diags ("(sig T (val matches : (-> (~b : string) (~a : string) bool)))\n" ^ matches));
    (* an inner module's sig too *)
    one_diag ~code:"type/mismatch"
      ~msg:"`matches` has labels (a b) in the signature and (~a ~b) in its definition; write the same labels in both"
      (Testlib.diags ("(module M (sig (val matches : (-> string string bool)))\n  " ^ matches ^ ")\n"));
    Run.eq ~show (Testlib.codes ("(sig T (val matches : (-> (~a : string) (~b : string) bool)))\n" ^ matches)) [])

(* functors, macro-internal vals, non-fn definitions, module paths and runtime checks *)
let fsig = "(fn z () : int 0)\n"  (* a first form that is not a sig, so (sig S ..) is a named sig *)

let init_functors_optionals () =
  Run.register "labels: functor applications keep their labels" (fun () ->
    let src =
      fsig ^ "(module N (fn f ((x : int)) : int x))\n(sig S (val f : (-> int int)))\n"
      ^ "(functor F ((X : S))\n  (fn g ((~a : int)) : int (X.f a))\n  (fn h ((k : int)) : int (g k)))\n(module A (F N))\n"
    in
    let o = emit (src ^ "(fn u () : int (A.g 2))\n") in
    contains o.ml "A.g ~a:2";
    contains o.ml "g ~a:k";
    one_diag ~code:"type/mismatch" ~msg:"`A.g` has labels (~a) here and (a) are expected; wrap it in a `lambda` or write the same labels"
      (Testlib.diags (src ^ "(fn w () : (-> int int) A.g)\n")));

  Run.register "labels: functor parameter sig vals" (fun () ->
    let src n =
      fsig ^ "(module N (fn f ((" ^ n ^ " : int)) : int x))\n(sig S (val f : (-> (~x : int) int)))\n"
      ^ "(functor F ((X : S))\n  (fn g ((b : int)) : int (X.f b)))\n(module A (F N))\n"
    in
    let o = emit (src "~x") in
    contains o.ml "val f : x:int -> int";
    contains o.ml "X.f ~x:b";
    one_diag ~code:"type/mismatch" ~msg:"`X.f` has labels (~x) here and (x) are expected; wrap it in a `lambda` or write the same labels"
      (Testlib.diags
         (fsig ^ "(module N (fn f ((~x : int)) : int x))\n(sig S (val f : (-> (~x : int) int)))\n"
        ^ "(functor F ((X : S))\n  (fn r () : (-> int int) X.f))\n(module A (F N))\n"));
    (* the argument module's labels must be the parameter signature's *)
    one_diag ~code:"type/mismatch"
      ~msg:"`f` has labels (~x) in the signature and (x) in its definition; write the same labels in both"
      (Testlib.diags (src "x"));
    one_diag ~code:"type/mismatch"
      ~msg:"`f` has labels (x) in the signature and (~x) in its definition; write the same labels in both"
      (Testlib.diags
         (fsig ^ "(module N (fn f ((~x : int)) : int x))\n(sig S (val f : (-> int int)))\n(functor F ((X : S))\n  (fn g ((b : int)) : int (X.f b)))\n(module A (F N))\n")));

  Run.register "labels: macro-internal vals print their labels" (fun () ->
    let o =
      emit
        "(module M (sig (macro twice) (val n : int))\n  (fn helper ((~x : int)) : int (* 2 x))\n  (val n : int 1)\n  (defmacro twice :usage \"(twice x)\" ((_ x) (helper (helper x)))))\n(fn use ((k : int)) : int (M.twice k))\n"
    in
    contains o.ml "val helper : x:int -> int (* macro-internal *)";
    contains o.ml "let helper ~(x : int) : int";
    contains o.ml "M.helper ~x:(M.helper ~x:k)");

  Run.register "labels: a non-fn definition's side of the mismatch" (fun () ->
    one_diag ~code:"type/mismatch"
      ~msg:"`matches` has labels (~a ~b) in the signature and (a b) in its definition; write the same labels in both"
      (Testlib.diags
         "(sig T (val matches : (-> (~a : string) (~b : string) bool)))\n(val matches : (-> string string bool) (lambda ((x : string) (y : string)) (= x y)))\n"));

  Run.register "labels: module paths, open, threading and runtime checks" (fun () ->
    let o =
      emit
        "(module M\n  (fn f ((~a : int) (b : int)) : int (+ a b))\n  (fn g () : int (f 1 2)))\n(fn h () : int (M.f 3 4))\n(open M)\n(fn k () : int (f 5 6))\n(fn pipe () : int (-> 7 (f 8)))\n(fn pipe2 () : int (->> 9 (f 10)))\n"
    in
    contains o.ml "f ~a:1 2";
    contains o.ml "M.f ~a:3 4";
    contains o.ml "f ~a:5 6";
    contains o.ml "f ~a:7 8";
    contains o.ml "f ~a:10 9";
    match with_nli "(val sub : (-> (~a : int) (~b : {b : int | (<= b a)}) {r : int | (>= r 0)}))\n" "(import L (ocaml \"l.nli\"))\n(fn f ((~x : int)) : int (requires (> x 0)) x)\n(fn g () : int (+ (f 3) (L.sub 5 2)))\n" with
    | Some f, [] -> (
        match Nl.Emit_file.file ~runtime_checks:true f with
        | Ok o ->
            contains o.ml "L.sub ~a:";
            contains o.ml "~b:";
            contains o.ml "f ~x:3";
            lacks o.ml "L.sub 5";
            lacks o.ml "L.sub rc"
        | Error _ -> failwith "emit")
    | _, ds -> failwith (show (List.map Nl.Diag.code ds)));

  (* definitions *)
  Run.register "labels: optional parameters type" (fun () ->
    Run.eq ~show (Testlib.codes
      "(fn j ((?joiner : string = \"\") (xs : (list string))) : string (String.concat joiner xs))\n\
       (fn h ((?headers : (list string)) (body : string)) : int (match headers ((Some hs) (List.length hs)) (None 0)))\n") []);
  Run.register "labels: optional-unerasable" (fun () ->
    let msg = "optional parameter `?b` can never be omitted: add a positional parameter after it, usually `()`" in
    one_diag ~code:"type/optional-unerasable" ~msg (Testlib.diags "(fn f ((~a : int) (?b : int)) : int a)\n");
    one_diag ~code:"type/optional-unerasable" ~msg (Testlib.diags "(fn g () : int (let ((f (lambda ((~a : int) ?b) a))) 1))\n");
    one_diag ~code:"type/optional-unerasable" ~msg (Testlib.diags "(fn g () : int (letrec ((f ((~a : int) ?b) a)) 1))\n");
    Run.eq ~show (Testlib.codes "(fn f ((~a : int) (?b : int) ()) : int a)\n") []);
  Run.register "labels: default must have the parameter's type" (fun () ->
    Run.eq ~show (Testlib.codes "(fn f ((?b : int = \"x\") ()) : int b)\n") [ "type/mismatch" ];
    (* an earlier parameter is visible in a default *)
    Run.eq ~show (Testlib.codes "(fn f ((a : int) (?b : int = a) ()) : int b)\n") []);
  Run.register "labels: lambda arrows carry labels" (fun () ->
    match Testlib.diags "(fn g () : int (lambda ((~a : int) (?b : int) ()) a))\n" with
    | [ d ] -> contains d.message "(-> (~a : int) (?b : int) unit int)"
    | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.message) ds)));
  Run.register "labels: fn scheme has payload type, body has option" (fun () ->
    (match Testlib.diags "(fn f ((?b : int) ()) : int 1)\n(fn g () : int f)\n" with
    | [ d ] -> contains d.message "(-> (?b : int) unit int)"
    | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.message) ds)));
    (* ?b : (option int) in the body; a defaulted one is int *)
    Run.eq ~show (Testlib.codes "(fn f ((?b : int) ()) : (option int) b)\n(fn g ((?c : int = 3) ()) : int c)\n") []);
  Run.register "labels: the () parameter is never bound" (fun () ->
    Run.eq ~show (Testlib.codes "(fn f (() ()) : int 1)\n(fn g () : int (let ((h (lambda (() ()) 2))) 3))\n") [];
    let o = emit "(fn f (() ()) : int 1)\n" in
    contains o.ml "let f () () : int = 1");
  Run.register "labels: param_value" (fun () ->
    let mk e : Nl.Tast.expr = { e; ty = Nl.Ty.int_; loc = Nl.Loc.dummy; path = [] } in
    let d = mk (Nl.Tast.Lit (Nl.Ast.LInt 3)) and om = mk Nl.Tast.Omit in
    let some = mk (Nl.Tast.Ctor { ml = "Some"; path = []; args = [ d ]; row_tag = false; fields = None }) in
    let pv = Nl.Tast.param_value in
    let po = Nl.Tast.POptional ("x", None) and pd = Nl.Tast.POptional ("x", Some d) in
    assert (match pv Nl.Tast.PNone d with Some x -> x == d | None -> false);
    assert (match pv po d with Some x -> x == d | None -> false);
    Run.eq (Option.map (fun (e : Nl.Tast.expr) -> e.e) (pv po om)) (Some Nl.Tast.Omit);
    assert (match pv pd om with Some x -> x == d | None -> false);
    assert (match pv pd some with Some x -> x == d | None -> false);
    assert (pv pd d = None);
    assert (pv pd (mk (Nl.Tast.Todo "x")) = None);
    assert (match pv (Nl.Tast.PLabelled "x") d with Some x -> x == d | None -> false))

(* application *)
let lf = "(fn f ((~x : int) (y : int)) : int (+ x y))\n"
let lg = "(fn g ((?x : int = 0) (~y : int) (z : int)) : int (+ x (+ y z)))\n"
let lp = "(fn p ((~x : a) (y : b)) : a x)\n"

(* the type of [e] after the definitions [defs] *)
let tyof defs e = bound_ty "v" (defs ^ "(fn u () : int (let ((v " ^ e ^ ")) 0))\n")

(* the arguments of the first application of [name] in fn [u] *)
let app_args ?(fn = "u") name src =
  let b = fn_body fn (Testlib.tast_file ~name:"t" src) in
  match
    List.find_map
      (fun (e : Nl.Tast.expr) -> match e.e with App ({ e = Var { ml; _ }; _ }, args) when ml = name -> Some args | _ -> None)
      (subexprs b)
  with
  | Some a -> a
  | None -> failwith ("no application of " ^ name)

let rec shape (e : Nl.Tast.expr) =
  match e.e with
  | Omit -> "Omit"
  | Lit (LInt n) -> string_of_int n
  | Var { ml; _ } -> ml
  | Ctor { ml; args; _ } -> "(" ^ String.concat " " (ml :: List.map shape args) ^ ")"
  | App (f, xs) -> "(app " ^ String.concat " " (shape f :: List.map shape xs) ^ ")"
  | Lambda (ps, b) -> "(lambda (" ^ String.concat " " (List.map fst ps) ^ ") " ^ shape b ^ ")"
  | Let (bs, b) -> "(let (" ^ String.concat " " (List.map (function Nl.Tast.PVar n, x -> "(" ^ n ^ " " ^ shape x ^ ")" | _, _ -> "(_)") bs) ^ ") " ^ shape b ^ ")"
  | Do xs -> "(do " ^ String.concat " " (List.map shape xs) ^ ")"
  | Lit (LString s) -> Printf.sprintf "%S" s
  | _ -> "?"

let codes_eq src want = Run.eq ~show (Testlib.codes src) want

let init_app () =
  Run.register "labels: omitted-labels total" (fun () ->
    codes_eq (lf ^ "(fn u () : int (f 1 2))") [];
    codes_eq (lg ^ "(fn u () : int (g 1 2))") [];
    Run.eq ~show (List.map shape (app_args "g" (lg ^ "(fn u () : int (g 1 2))"))) [ "Omit"; "1"; "2" ]);

  Run.register "labels: positional partial" (fun () ->
    Run.eq ~show:Fun.id (tyof lf "(f 1)") "(-> (~x : int) int)";
    Run.eq ~show:Fun.id (tyof lg "(g 1)") "(-> (~y : int) int)";
    Run.eq ~show:Fun.id (tyof lg "(g ~y:2)") "(-> (?x : int) int int)";
    (* a prefix: no eta-expansion *)
    Run.eq ~show:Fun.id (tyof "(fn q ((a : int) (~x : int) (y : int)) : int (+ a (+ x y)))\n" "(q 1)") "(-> (~x : int) int int)");

  Run.register "labels: total rule keeps a trailing optional" (fun () ->
    (* OCaml 5.2: an optional is erased only while a positional argument remains, under the total
       rule too (h 1 : ?x:int -> unit for h : a:int -> ?x:int -> unit); such types come from a .nli *)
    let nli = "(val h : (-> (~a : int) (?x : int) unit))\n(val k : (-> int (?x : int) unit))\n" in
    let ty e =
      match with_nli nli ("(import L (ocaml \"l.nli\"))\n(fn u () : int (let ((v " ^ e ^ ")) 0))\n") with
      | Some f, [] -> (
          match List.find_map (fun (x : Nl.Tast.expr) -> match x.e with Let ([ (PVar "v", b) ], _) -> Some b.ty | _ -> None) (subexprs (fn_body "u" f)) with
          | Some t -> Nl.Ty.to_string t
          | None -> failwith "no let")
      | _, ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    Run.eq ~show:Fun.id (ty "(L.h 1)") "(-> (?x : int) unit)";
    Run.eq ~show:Fun.id (ty "(L.k 1)") "(-> (?x : int) unit)";
    Run.eq ~show:Fun.id (ty "(L.h ~x:2 ~a:1)") "unit");

  Run.register "labels: labelled calls" (fun () ->
    codes_eq (lg ^ "(fn u ((x : int) (y : int)) : int (g ~y ~x 3))") [];
    codes_eq (lg ^ "(fn u ((o : (option int))) : int (g ?x:o ~y:1 2))") [];
    codes_eq (lg ^ "(fn u ((x : (option int))) : int (g ?x ~y:1 2))") [];
    one_diag ~code:"type/unknown-label" ~msg:"`g` has no parameter `~w`; it takes (?x ~y _)" (Testlib.diags (lg ^ "(fn u () : int (g ~w:1 ~y:1 2))"));
    one_diag ~code:"type/unknown-label" ~msg:"`g` takes `~y`, not `?y`" (Testlib.diags (lg ^ "(fn u () : int (g ?y:(Some 1) 2))")));

  Run.register "labels: over-application" (fun () ->
    Run.eq ~show:Fun.id (tyof lp "(p 1 2)") "(-> (~x : (-> int a)) a)";
    match List.filter Nl.Diag.is_error (Testlib.diags (lf ^ "(fn u () : int (f 1 2 3))")) with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "type/arity";
        Run.eq ~show:Fun.id d.message "f takes 2 arguments, 3 given; label it"
    | ds -> failwith (show (List.map Nl.Diag.code ds)));

  Run.register "labels: over-application past a free labelled parameter" (fun () ->
    (* OCaml 5.2 gives q 1 2 : k:(int -> int -> 'c) -> 'c; the free ~k forces eta *)
    let q = "(fn q ((y : int) (~k : (-> int r))) : r (k y))\n" in
    Run.eq ~show:Fun.id (tyof q "(q 1 2)") "(-> (~k : (-> int int a)) a)";
    let b = fn_body "u" (Testlib.tast_file ~name:"t" (q ^ "(fn u () : (-> (~k : (-> int int int)) int) (q 1 2))\n")) in
    Run.eq ~show:Fun.id (shape b) "(lambda (k$) (app q 1 k$ 2))";
    codes_eq (q ^ "(fn u () : int (q 1 2))\n") [ "type/mismatch" ]);

  Run.register "labels: arity counts the parameters a call can fill" (fun () ->
    match List.filter Nl.Diag.is_error (Testlib.diags (lg ^ "(fn u () : int (g 1 2 3 4))")) with
    | [ d ] -> Run.eq ~show:Fun.id d.message "g takes 2 arguments, 4 given; label it"
    | ds -> failwith (show (List.map Nl.Diag.code ds)));

  Run.register "labels: optional erased by a positional call" (fun () ->
    let fo = "(fn fo ((?x : int = 0) (y : int)) : int (+ x y))\n" in
    Run.eq ~show (List.map shape (app_args "fo" (fo ^ "(fn u () : int (fo 1))\n"))) [ "Omit"; "1" ]);

  Run.register "labels: unknown callee with an optional argument" (fun () ->
    contains (bound_ty "k" "(fn u () : int (let ((k (lambda (h) (h ?x:(Some 1) 2)))) 0))") "(-> (?x : int) int");

  Run.register "labels: unknown callee" (fun () ->
    contains (bound_ty "k" "(fn u () : int (let ((k (lambda (h) (h 2 ~x:1)))) 0))") "(-> (-> int (~x : int) a) a)");

  Run.register "labels: punned ?h not an option" (fun () ->
    codes_eq (lg ^ "(fn u ((x : string)) : int (g ?x ~y:1 2))") [ "type/mismatch" ]);

  Run.register "labels: label on a shim" (fun () ->
    one_diag ~code:"type/unknown-label" ~msg:"`String.trim` has no parameter `~s`; it takes (_)" (Testlib.diags "(fn u () : string (String.trim ~s:\"a\"))"));

  Run.register "labels: reordered args evaluate in written order" (fun () ->
    let f2 = "(fn f2 ((~x : int) (~y : int)) : int (- x y))\n" in
    let b = fn_body "u" (Testlib.tast_file ~name:"t" (f2 ^ "(fn u ((n : int)) : int (f2 ~y:(+ n 1) ~x:(+ n 2)))\n")) in
    (match b.e with
    | Let ([ (PVar a, ea); (PVar c, ec) ], { e = App ({ e = Var { ml = "f2"; _ }; _ }, [ { e = Var { ml = a'; _ }; _ }; { e = Var { ml = c'; _ }; _ } ]); _ }) ->
        Run.eq ~show:Fun.id (shape ea) "(app + n 1)";
        Run.eq ~show:Fun.id (shape ec) "(app + n 2)";
        Run.eq ~show:Fun.id a' c;
        Run.eq ~show:Fun.id c' a
    | _ -> failwith ("shape: " ^ shape b));
    (* in order, or one non-trivial argument: no binding *)
    Run.eq ~show:Fun.id (shape (fn_body "u" (Testlib.tast_file ~name:"t" (f2 ^ "(fn u ((n : int)) : int (f2 ~y:(+ n 1) ~x:n))\n")))) "(app f2 n (app + n 1))";
    Run.eq ~show:Fun.id (shape (fn_body "u" (Testlib.tast_file ~name:"t" (f2 ^ "(fn u ((n : int)) : int (f2 ~x:(+ n 2) ~y:(+ n 1)))\n")))) "(app f2 (app + n 2) (app + n 1))");

  Run.register "labels: canonical App" (fun () ->
    let args e = List.map shape (app_args "g" (lg ^ "(fn u ((o : (option int))) : int " ^ e ^ ")\n")) in
    Run.eq ~show (args "(g ~y:1 2)") [ "Omit"; "1"; "2" ];
    Run.eq ~show (args "(g ~x:5 ~y:1 2)") [ "(Some 5)"; "1"; "2" ];
    Run.eq ~show (args "(g ?x:o ~y:1 2)") [ "o"; "1"; "2" ]);

  Run.register "labels: eta-expansion" (fun () ->
    let b = fn_body "u" (Testlib.tast_file ~name:"t" (lf ^ "(fn u () : (-> (~x : int) int) (f 1))\n")) in
    Run.eq ~show:Fun.id (shape b) "(lambda (x$) (app f x$ 1))";
    Run.eq ~show:Fun.id (Nl.Ty.to_string b.ty) "(-> (~x : int) int)";
    (* a supplied non-atom is evaluated once, before the lambda; a captured name is avoided *)
    let b = fn_body "u" (Testlib.tast_file ~name:"t" (lf ^ "(fn u ((x : int)) : (-> (~x : int) int) (f (+ x 1)))\n")) in
    match b.e with
    | Let ([ (PVar t, _) ], { e = Lambda ([ (x', _) ], { e = App (_, [ { e = Var { ml = x''; _ }; _ }; { e = Var { ml = t'; _ }; _ } ]); _ }); _ }) ->
        Run.eq ~show:Fun.id t' t;
        Run.eq ~show:Fun.id x'' x';
        assert (x' <> "x" && t <> "x")
    | _ -> failwith ("eta shape: " ^ shape b));

  Run.register "labels: labelled arguments in predicates" (fun () ->
    let m = "(measure m ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (m t)))))\n" in
    codes_eq (m ^ "(fn f ((l : (list int))) : int (requires (> (m ~l:l) 0)) 1)\n") [ "type/unknown-label" ];
    codes_eq (m ^ "(fn f ((l : (list int))) : int (do (assert (> (m ~l:l) 0)) 1))\n") [ "type/unknown-label" ];
    codes_eq (m ^ "(fn f ((l : (list int))) : int (ensures (> (m ~l:l) 0)) 1)\n") [ "type/unknown-label" ];
    Run.eq ~show (Testlib.refine_codes (m ^ "(fn g ((l : {l : (list int) | (> (m ~l:l) 0)})) : int 1)\n")) [ "refine/bad-pred" ]);

  Run.register "labels: threading macros keep call-site labels" (fun () ->
    let j = "(fn j ((?joiner : string = \"\") (xs : (list string))) : string (String.concat joiner xs))\n" in
    let src = j ^ "(fn u ((xs : (list string))) : string (-> xs (j ~joiner:\",\")))\n(fn w ((xs : (list string))) : string (->> xs (j ~joiner:\",\")))\n" in
    codes_eq src [];
    Run.eq ~show (List.map shape (app_args "j" src)) [ "(Some \",\")"; "xs" ];
    Run.eq ~show (List.map shape (app_args ~fn:"w" "j" src)) [ "(Some \",\")"; "xs" ];
    Run.eq ~show (List.map shape (app_args "j" (j ^ "(fn u ((xs : (list string))) : string (-> xs (j)))\n"))) [ "Omit"; "xs" ])

(* signatures, first-class use, the VC *)
let first_class_msg = "`matches` has labels (~a ~b) here and (a b) are expected; wrap it in a `lambda` or write the same labels"

let init_optionals () =
  Run.register "labels: sig and definition labels must agree (optionals)" (fun () ->
    Run.eq ~show (Testlib.codes "(sig T (val f : (-> (?x : int) unit int)))\n(fn f ((?x : int = 1) ()) : int x)\n") [];
    one_diag ~code:"type/mismatch"
      ~msg:"`f` has labels (~x u) in the signature and (?x u) in its definition; write the same labels in both"
      (Testlib.diags "(sig T (val f : (-> (~x : int) unit int)))\n(fn f ((?x : int = 1) (u : unit)) : int x)\n");
    (* a nested difference is reported too *)
    Run.eq ~show (Testlib.codes "(sig T (val f : (-> (-> (~a : int) int) int)))\n(fn f ((g : (-> int int))) : int (g 1))\n") [ "type/mismatch" ]);

  Run.register "labels: first-class use" (fun () ->
    let k = "(fn k ((f : (-> string string bool))) : bool (f \"a\" \"b\"))\n" in
    one_diag ~code:"type/mismatch" ~msg:first_class_msg (Testlib.diags (matches ^ "(val h : (-> string string bool) matches)\n"));
    one_diag ~code:"type/mismatch" ~msg:first_class_msg (Testlib.diags (matches ^ k ^ "(fn use () : bool (k matches))\n"));
    let kl = "(fn kl ((f : (-> (~a : string) (~b : string) bool))) : bool (f ~a:\"a\" ~b:\"b\"))\n" in
    Run.eq ~show (Testlib.codes (matches ^ kl ^ "(fn use () : bool (kl matches))\n")) [];
    Run.eq ~show
      (Testlib.codes
         "(type r (record (render : (-> (~location : string) string))))\n(fn rend ((~location : string)) : string location)\n(fn mk () : r {render rend})\n")
      []);

  Run.register "labels: VC sees the default" (fun () ->
    let rc = Testlib.refine_codes in
    Run.eq ~show (rc "(fn f ((?n : {v : int | (> v 0)} = 1) ()) : int n)\n") [];
    Run.eq ~show (rc "(fn f ((?n : {v : int | (> v 0)} = 0) ()) : int n)\n") (rc "(val m : {v : int | (> v 0)} 0)\n");
    let g = "(fn g ((?n : int = 10) ()) : int (requires (> n 0)) n)\n" in
    Run.eq ~show (rc (g ^ "(fn u () : int (g ()))\n")) [];
    Run.eq ~show (rc (g ^ "(fn u () : int (g ~n:0 ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (g ^ "(fn u () : int (g ~n:5 ()))\n")) [];
    let h = "(fn h ((?xs : (list int)) ()) : int (match xs ((Some l) (List.length l)) (None 0)))\n" in
    Run.eq ~show (rc (h ^ "(fn u () : int (+ (h ()) (+ (h ~xs:[1] ()) (h ?xs:None ()))))\n")) []);

  Run.register "labels: decreases over a defaulted optional" (fun () ->
    let src = "(fn c ((?n : int = 3) ()) : int (decreases n) (if (<= n 0) 0 (c ~n:(- n 1) ())))\n" in
    Run.eq ~show (Testlib.refine_codes src) [];
    Run.eq ~show (Testlib.total_codes src) [];
    (* the plain form: no total/* code (its (= n 0) base case leaves the measure's sign to the VC) *)
    Run.eq ~show (Testlib.codes "(fn c ((?n : int = 3) ()) : int (decreases n) (if (= n 0) 0 (c ~n:(- n 1) ())))\n") [];
    (* structural: [~xs:t] passes the payload [t], a sub-term of [xs] (Total through param_value) *)
    let len call = "(val empty : (list int) [])\n(fn len ((?xs : (list int) = empty) ()) : int (match xs ([] 0) ((:: _ t) (+ 1 " ^ call ^ "))))\n" in
    Run.eq ~show (Testlib.codes (len "(len ~xs:t ())")) [];
    Run.eq ~show (Testlib.codes (len "(len ~xs:xs ())")) [ "total/no-decrease" ];
    Run.eq ~show (Testlib.codes (len "(len ())")) [ "total/no-decrease" ]);

  Run.register "labels: optional named by a later component" (fun () ->
    match with_nli "(val f : (-> (?n : int) (m : {v : int | (> v n)}) int))\n" "(import L (ocaml \"l.nli\"))\n(fn u () : int (L.f 1))\n" with
    | _, ds ->
        one_diag ~code:"refine/bad-pred" ~msg:"an optional parameter `?n` may be absent and cannot be named by a later component" ds;
        (* a sig val likewise; a component's own binder [n] is not the parameter *)
        one_diag ~code:"refine/bad-pred" ~msg:"an optional parameter `?n` may be absent and cannot be named by a later component"
          (Testlib.diags "(sig T (val f : (-> (?n : int) (m : {v : int | (> v n)}) int)))\n(fn f ((?n : int) (m : int)) : int m)\n");
        Run.eq ~show (Testlib.codes "(sig T (val f : (-> (?n : int) {n : int | (> n 0)} int)))\n(fn f ((?n : int) (m : {n : int | (> n 0)})) : int m)\n") [])

let init_optionals_vc () =
  Run.register "labels: every path of an optional's value reaches its contract" (fun () ->
    let rc = Testlib.refine_codes in
    let f = "(fn f ((?n : {v : int | (> v 0)} = 1) ()) : {r : int | (> r 0)} n)\n" in
    (* [?x:e] into a defaulted parameter: the payload is checked; the value is otherwise unknown *)
    Run.eq ~show (rc (f ^ "(fn u () : int (f ?n:(Some 0) ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (f ^ "(fn u ((o : (option int))) : int (f ?n:o ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (f ^ "(fn u () : int (+ (f ?n:(Some 3) ()) (+ (f ()) (f ~n:2 ()))))\n")) [];
    (* a default naming an earlier parameter is that argument's value *)
    let g = "(fn g ((a : int) (?b : int = a) ()) : int (requires (> b 0)) b)\n" in
    Run.eq ~show (rc (g ^ "(fn u () : int (g 1 ()))\n")) [];
    Run.eq ~show (rc (g ^ "(fn u () : int (g 0 ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (g ^ "(fn u () : int (g 0 ~b:1 ()))\n")) [];
    (* without a default the value is the option; its refinement is on the payload *)
    let h = "(fn h ((?n : {v : int | (> v 0)}) ()) : {r : int | (> r 0)} (match n ((Some k) k) (None 1)))\n" in
    Run.eq ~show (rc (h ^ "(fn u () : int (h ~n:0 ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (h ^ "(fn u ((o : (option int))) : int (h ?n:o ()))\n")) [ "refine/precondition" ];
    Run.eq ~show (rc (h ^ "(fn u () : int (+ (h ~n:3 ()) (+ (h ()) (h ?n:(Some 2) ()))))\n")) [];
    (* through a sealing signature: no default is visible; the definition's default is checked *)
    let m d call =
      "(module M (sig (val f : (-> (?n : {v : int | (> v 0)}) unit int)))\n  (fn f ((?n : {v : int | (> v 0)} = " ^ d ^ ") ()) : int n))\n(fn u () : int " ^ call ^ ")\n"
    in
    Run.eq ~show (rc (m "1" "(+ (M.f ()) (M.f ~n:2 ()))")) [];
    Run.eq ~show (rc (m "1" "(M.f ~n:0 ())")) [ "refine/precondition" ];
    Run.eq ~show (rc (m "0" "(M.f ())")) (rc "(val m : {v : int | (> v 0)} 0)\n");
    (* the signature's payload type is what callers establish *)
    Run.eq ~show (rc "(sig T (val f : (-> (?n : int) unit int)))\n(fn f ((?n : {v : int | (> v 0)} = 1) ()) : int n)\n") [ "refine/violated" ];
    (* a .nli optional is option-level *)
    let d = Testlib.temp_dir "nl-labels" "" in
    Out_channel.with_open_bin (Filename.concat d "l.nli") (fun oc -> output_string oc "(val f : (-> (?n : {v : int | (> v 0)}) unit int))\n");
    let codes call = Testlib.refine_codes ~file:(Filename.concat d "t.nl") ("(import L (ocaml \"l.nli\"))\n(fn u () : int " ^ call ^ ")\n") in
    Run.eq ~show (codes "(+ (L.f ()) (L.f ~n:1 ()))") [];
    Run.eq ~show (codes "(L.f ~n:0 ())") [ "refine/precondition" ])

(* letrecs, option-bound optionals, refined arrows, emission and eta-contraction *)
let init_optionals_emit () =
  Run.register "labels: a letrec's own group has no labels" (fun () ->
    (* f xs -> g (Some xs) -> f xs: [Some xs] into g's parameter is not [xs] *)
    codes_eq
      "(fn f ((?d : int = 0) (xs : (list int))) : int\n  (letrec ((g (o) (match o ((Some l) (f l)) (None 0))))\n    (g (Some xs))))\n"
      [ "total/no-decrease" ]);

  Run.register "labels: an option-bound optional's payload as a first-class value" (fun () ->
    let rc = Testlib.refine_codes in
    let h p = "(fn h ((?n : {v : int | " ^ p ^ "}) ()) : int (match n ((Some k) (/ 10 k)) (None 1)))\n" in
    let uses =
      [ "(fn caller ((f : (-> (?n : int) unit int))) : int (f ~n:0 ()))\n(fn u () : int (caller h))\n";
        "(fn u () : int (let ((f h)) (f ~n:0 ())))\n";
        "(val f : (-> (?n : int) unit int) h)\n(fn u () : int (f ~n:0 ()))\n" ]
    in
    List.iter (fun u -> Run.eq ~show (rc (h "(<> v 0)" ^ u)) [ "refine/precondition" ]) uses;
    (* a payload refinement every value satisfies: nothing to require *)
    List.iter (fun u -> Run.eq ~show (rc ("(fn h ((?n : {v : int | (or (> v 0) (<= v 0))}) ()) : int (match n ((Some k) k) (None 1)))\n" ^ u)) []) uses);

  Run.register "labels: runtime entry check of an option-bound optional" (fun () ->
    let f = Testlib.tast_file ~name:"t" "(fn h ((?n : {v : int | (<> v 0)}) ()) : int (match n ((Some k) (/ 10 k)) (None 1)))\n" in
    match Nl.Emit_file.file ~runtime_checks:true f with
    | Ok o ->
        contains o.ml "Nl_rt.check";
        contains o.ml "requires (<> v 0)";
        contains o.ml "| None -> true";
        (* the definition is a real optional parameter, so the check runs end to end *)
        contains o.ml "let h ?(n : int option) () : int =";
        contains o.ml "(match n with Some rc_some";
        (* the .nli call site likewise checks the payload *)
        (match with_nli "(val f : (-> (?n : {v : int | (<> v 0)}) unit int))\n" "(import L (ocaml \"l.nli\"))\n(fn u () : int (L.f ~n:3 ()))\n" with
        | Some f, [] -> (
            match Nl.Emit_file.file ~runtime_checks:true f with
            | Ok o ->
                contains o.ml "requires (<> v 0)";
                contains o.ml "| None -> true"
            | Error _ -> failwith "emit nli")
        | _, ds -> failwith (show (List.map Nl.Diag.code ds)))
    | Error _ -> failwith "emit");

  Run.register "labels: a refined arrow with an optional component is unsupported, by name" (fun () ->
    match
      List.filter
        (fun (d : Nl.Diag.t) -> d.code = "refine/unsupported")
        (Testlib.refine_diags
           "(fn h ((?n : int) ()) : int 1)\n(fn caller ((f : (-> (?n : int) unit {r : int | (> r 0)}))) : int (f ()))\n(fn u () : int (caller h))\n")
    with
    | [ d ] -> contains d.message "a function into a refined arrow with an optional component is not checked"
    | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds)));

  (* emission *)
  Run.register "labels: emission of definitions, calls and lambdas" (fun () ->
    let f = "(fn f ((~a : int) (?b : int) (?c : int = 3) ()) : int a)\n(fn g ((n : int)) : int n)\n(fn h ((n : int)) : int n)\n" in
    let o = emit (f ^ "(fn u1 () : int (f ~a:1 ()))\n(fn u2 () : int (f ~a:1 ~b:2 ()))\n(fn u3 ((o : (option int))) : int (f ~a:1 ?b:o ()))\n(fn u4 () : int (f () ~a:1))\n(fn u5 ((o : (option int))) : int (f ~a:(g 1) ?b:o ()))\n") in
    contains o.ml "let f ~(a : int) ?(b : int option) ?(c : int = 3) () : int =";
    contains o.ml "f ~a:1 ()";
    lacks o.ml "f ~a:1 () ()";
    contains o.ml "f ~a:1 ~b:2 ()";
    contains o.ml "f ~a:1 ?b:o ()";
    count o.ml "f ~a:1 ()" |> fun n -> if n < 2 then failwith "out-of-order call not canonical";
    contains o.ml "f ~a:(g 1) ?b:o ()";
    lacks o.ml "None";
    (* reordered non-atoms: let-bound in written order *)
    let o = emit (f ^ "(fn u () : int (f ?b:(Some (h 2)) ~a:(g 1) ()))\n") in
    contains o.ml "let ";
    if not (has o.ml "f ~a:") then failwith o.ml;
    let i_h = Str.search_forward (Str.regexp_string "h 2") o.ml 0 and i_g = Str.search_forward (Str.regexp_string "g 1") o.ml 0 in
    if i_h > i_g then failwith ("written order lost:\n" ^ o.ml);
    (* lambda and letrec binders *)
    let o = emit "(fn q () : int (let ((k (lambda ((~x : int) (?y : int) ()) x))) (k ~x:1 ())))\n" in
    contains o.ml "fun ~x ?y () ->";
    let o = emit "(fn q () : int (letrec ((go ((~acc : (list int)) (xs : (list int))) (match xs ([] 0) ((:: _ t) (go ~acc:acc t))))) (go ~acc:[] [1])))\n" in
    contains o.ml "let rec go ~acc xs =";
    (* the () parameter in a lambda and a letrec *)
    let o = emit "(fn q () : int (let ((k (lambda (() (x : int)) x))) (k () 1)))\n(fn r () : int (letrec ((go (() (n : int)) n)) (go () 2)))\n" in
    contains o.ml "fun () x ->";
    contains o.ml "let rec go () n =");
  Run.register "labels: eta-contraction" (fun () ->
    let o =
      emit
        "(fn joinStrings ((?joiner : string = \"\") (xs : (list string))) : string (String.concat joiner xs))\n(fn j ((rows : (list (list string)))) : (list string) (List.map (joinStrings ~joiner:\",\") rows))\n"
    in
    contains o.ml "List.map (joinStrings ~joiner:\",\") rows";
    lacks o.ml "fun";
    let o = emit "(fn f ((~x : int) (y : int)) : int (+ x y))\n(fn u () : (-> (~x : int) int) (f 1))\n" in
    contains o.ml "= f 1";
    lacks o.ml "fun";
    (* a leading positional argument does not contract *)
    let o = emit "(fn f ((a : int) (b : int)) : int (+ a b))\n(fn u () : (-> int int) (lambda ((z : int)) (f z 1)))\n(fn v () : (-> int int) (lambda ((z : int)) (f 1 z)))\n" in
    contains o.ml "fun z -> f z 1";
    (* a file without labels is unchanged: no contraction *)
    contains o.ml "fun z -> f 1 z";
    (* a user-written lambda never contracts, whatever its shape *)
    let o = emit "(fn f ((~x : int) (a : int) (b : int)) : int (+ x (+ a b)))\n(fn u () : (-> int int) (lambda ((z : int)) (f ~x:0 z 1)))\n(fn v () : (-> int int) (lambda ((z : int)) (f ~x:0 1 z)))\n" in
    contains o.ml "fun z -> f ~x:0 z 1";
    contains o.ml "fun z -> f ~x:0 1 z";
    (* the compiler eta of a partial application with a trailing positional is the partial application *)
    let o = emit "(fn f ((~x : int) (a : int) (b : int)) : int (+ x (+ a b)))\n(fn v () : (-> int int) (f ~x:0 1))\n" in
    contains o.ml "= f ~x:0 1\n";
    (* an omitted optional needs a kept positional after it *)
    let o = emit "(fn f ((?o : int) (a : int)) : int a)\n(fn u () : (-> int int) (lambda ((z : int)) (f z)))\n" in
    contains o.ml "fun z -> f z");
  Run.register "labels: annotated optional-arrow binders" (fun () ->
    let o = emit "(fn q () : int ((lambda ((k : (-> (~x : int) (?o : int) unit int))) (k ~x:1 ())) (lambda ((~x : int) (?o : int) ()) x)))\n" in
    contains o.ml "fun (k : x:int -> ?o:int -> unit -> int) ->";
    let o = emit "(fn q () : int (letrec ((go ((k : (-> (~x : int) (?o : int) unit int))) (k ~x:1 ()))) (go (lambda ((~x : int) (?o : int) ()) x))))\n" in
    contains o.ml "go (k : x:int -> ?o:int -> unit -> int)";
    (* an optional arrow nested in a constructor annotates too *)
    let o = emit "(fn q ((xs : (list (-> (?o : int) unit int)))) : int ((lambda ((ys : (list (-> (?o : int) unit int)))) (match ys ([] 0) ((:: k _) (k ())))) xs))\n" in
    contains o.ml "fun (ys : (?o:int -> unit -> int) list) ->");
  Run.register "labels: labelled signature vals" (fun () ->
    let o = emit "(sig T (val respond : (-> (~request : string) (?headers : (list string)) (~status : int) (~body : string) unit string)) (val run : (-> (~f : (-> (~name : string) string)) string)))\n(fn respond ((~request : string) (?headers : (list string)) (~status : int) (~body : string) ()) : string request)\n(fn run ((~f : (-> (~name : string) string))) : string (f ~name:\"a\"))\n" in
    match o.mli with
    | Some mli ->
        let mli = Str.global_replace (Str.regexp "[ \n]+") " " mli in
        contains mli "val respond : request:string -> ?headers:string list -> status:int -> body:string -> unit -> string";
        contains mli "val run : f:(name:string -> string) -> string"
    | None -> failwith "no mli");
  Run.register "labels: record field call" (fun () ->
    let o = emit "(type r (record (render : (-> (~location : int) int))))\n(fn u ((r : r) (l : int)) : int ((. r render) ~location:l))\n" in
    contains o.ml "r.render ~location:l");
  Run.register "labels: a .nli labelled value under open and qualified, with runtime checks" (fun () ->
    match
      with_nli "(val sub : (-> (~a : int) (?o : int) (~b : {b : int | (<= b a)}) unit int))\n"
        "(import L (ocaml \"l.nli\"))\n(fn u () : int (L.sub ~a:5 ~b:2 ()))\n(open L)\n(fn w () : int (sub ~a:5 ~b:2 ()))\n"
    with
    | Some f, [] -> (
        match Nl.Emit_file.file ~runtime_checks:true f with
        | Ok o ->
            contains o.ml "L.sub ~a:";
            (* under (open L) the interop item is still bound by its OCaml name *)
            if count o.ml "L.sub ~a:" <> 2 then failwith o.ml;
            lacks o.ml "None";
            lacks o.ml "Omit"
        | Error _ -> failwith "emit")
    | _, ds -> failwith (show (List.map Nl.Diag.code ds)));
  Run.register "labels: no runtime check for an omitted optional of a .nli call" (fun () ->
    match
      with_nli "(val sub : (-> (~a : int) (?n : {v : int | (<> v 0)}) unit int))\n"
        "(import L (ocaml \"l.nli\"))\n(fn u () : int (L.sub ~a:5 ()))\n(fn w () : int (L.sub ~a:5 ~n:3 ()))\n"
    with
    | Some f, [] -> (
        match Nl.Emit_file.file ~runtime_checks:true f with
        | Ok o ->
            (* one check: the supplied ~n:3 *)
            if count o.ml "Nl_rt.check" <> 1 then failwith ("expected exactly one check:\n" ^ o.ml);
            lacks o.ml "match None"
        | Error _ -> failwith "emit")
    | _, ds -> failwith (show (List.map Nl.Diag.code ds)));
  Run.register "labels: eta guards and renamed optional binder" (fun () ->
    (* a removed optional followed by a kept positional stays a fun *)
    let o = emit "(fn g2 ((?o : int) (a : int) (b : int)) : int (+ a b))\n(fn u () : (-> (?o : int) int int) (lambda ((?o : int) (b : int)) (g2 ?o:o 5 b)))\n" in
    contains o.ml "fun ?o b -> g2 ?o 5 b";
    (* a user lambda prints as a fun; the compiler eta of (h2 5), an Omit with a
       kept positional after it, contracts *)
    let o = emit "(fn h2 ((~p : int) (?o : int) (a : int) (b : int)) : int (+ p (+ a b)))\n(fn u () : (-> (~p : int) int int) (lambda ((~p : int) (b : int)) (h2 ~p:p 5 b)))\n" in
    contains o.ml "fun ~p b -> h2 ~p 5 b";
    let o = emit "(fn h2 ((~p : int) (?o : int) (a : int) (b : int)) : int (+ p (+ a b)))\n(fn u () : (-> (~p : int) int int) (h2 5))\n" in
    contains o.ml "= h2 5";
    lacks o.ml "fun";
    (* a renamed binder spells ?x:(x' : T option) *)
    let o = emit "(fn f ((?ref : int) ()) : int (match ref ((Some v) v) (None 0)))\n" in
    contains o.ml "?ref:(ref_ : int option)");
  (* [] as an optional default; labels kept through type declarations *)
  Run.register "labels: [] as an optional default" (fun () ->
    let src =
      "(fn pop ((?acc : (list int) = []) (xs : (list int))) : (list int) (decreases xs) (match xs ([] (List.rev acc)) ((:: _ []) (List.rev acc)) ((:: x rest) (pop ~acc:(:: x acc) rest))))\n\
       (fn use () : (list int) (pop [1 2 3]))\n"
    in
    Run.eq ~show (Testlib.codes src) [];
    let o = emit src in
    contains o.ml "?(acc : int list = [])");
  Run.register "labels: record field arrow keeps its label" (fun () ->
    let ty = "(type handler (record (register : (-> (~name : string) string))))\n" in
    let o = emit ty in
    contains o.ml "register : name:string -> string";
    (match Testlib.diags (ty ^ "(fn bad ((h : handler)) : int (. h register))\n") with
    | [ d ] -> contains d.message "(-> (~name : string) string)"
    | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.message) ds)));
    let use = ty ^ "(fn mk () : handler {register (lambda ((~name : string)) name)})\n(fn go ((h : handler)) : string ((. h register) ~name:\"x\"))\n" in
    Run.eq ~show (Testlib.codes use) [];
    contains (emit use).ml "h.register ~name:\"x\"");
  Run.register "labels: variant payload and alias arrows keep their labels" (fun () ->
    let o = emit "(type recipe (| (Simple (-> (~location : string) string))))\n" in
    contains o.ml "Simple of (location:string -> string)";
    let src = "(type render (-> (?pad : char) int string string))\n(fn r ((?pad : char) (n : int) (s : string)) : string s)\n(val f : render r)\n" in
    contains (emit "(type render (-> (?pad : char) int string string))\n").ml "type render = ?pad:char -> int -> string -> string";
    Run.eq ~show (Testlib.codes src) []);

  (* the _ binder rule: [(~_x : T)] is label [x], binder [_x] *)
  let sw = "(fn f ((~_sw : int) (x : int)) : int x)\n" in
  Run.register "labels: _ binder emits ~x:(_x : T)" (fun () ->
    let o = emit ("(sig T (val f : (-> (~sw : int) int int)))\n" ^ sw) in
    contains o.ml "~sw:(_sw : int)";
    contains (Option.get o.mli) "val f : sw:int -> int -> int");
  Run.register "labels: ?_ binder with default" (fun () ->
    contains (emit "(fn g ((?_n : int = 3) ()) : int 0)\n").ml "?n:(_n : int = 3)";
    contains (emit "(fn g ((?_n : int) ()) : int 0)\n").ml "?n:(_n : int option)");
  Run.register "labels: _ binder on lambda and letrec" (fun () ->
    contains (emit "(val l : (-> (~k : int) int int) (lambda ((~_k : int) (y : int)) y))\n").ml "~k:_k";
    contains (emit "(fn u () : int (letrec ((go ((~_k : int) (y : int)) y)) (go ~k:1 2)))\n").ml "~k:_k");
  Run.register "labels: _ binder matches the sig" (fun () ->
    let s = "(sig T (val f : (-> (~sw : int) int int)))\n" in
    Run.eq ~show (Testlib.codes (s ^ sw)) [];
    Run.eq ~show (Testlib.codes (s ^ "(fn f ((~sw : int) (x : int)) : int x)\n")) []);
  Run.register "labels: call-site ~_x unchanged" (fun () ->
    match with_nli "(val h : (-> (~_x : int) int))\n" "(import M (ocaml \"l.nli\"))\n(fn c () : int (M.h ~_x:1))\n" with
    | Some f, [] -> (match Nl.Emit_file.file f with Ok o -> contains o.ml "M.h ~_x:1" | Error _ -> failwith "emit")
    | _ -> failwith "check");
  Run.register "labels: _ binder under dev-profile warnings" (fun () ->
    let d = Testlib.temp_dir "nl-labels" "" in
    let o = emit sw in
    Out_channel.with_open_bin (Filename.concat d "t.ml") (fun oc -> output_string oc o.ml);
    let cmd =
      Filename.quote_command "ocamlfind"
        [ "ocamlopt"; "-w"; "@1..3@5..28@30..39@43@46..47@49..57@61..62@67@69@70-40-41-42-44-45-48-58-59-60-66-70"; "-c"; Filename.concat d "t.ml" ]
    in
    Run.eq ~show:string_of_int (Sys.command cmd) 0)
