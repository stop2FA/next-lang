(* The label surface: [~x:] / [?x:] tokens, labelled and optional parameters, call-site labels, the [()]
   unit parameter, labelled arrows at any depth. *)
open Nl.Ast

let prog s = Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" s).tops
let expr_of s = match prog ("(val v : int " ^ s ^ ")") with
  | [ { t = Val { body; _ }; _ } ], [] -> body
  | _, ds -> failwith (Printf.sprintf "expr %s: %d diagnostics" s (List.length ds))

let diag src =
  match snd (prog src) with
  | [ (d : Nl.Diag.t) ] -> Run.eq ~show:Fun.id d.code "parse/bad-form"; d.message
  | ds -> failwith (Printf.sprintf "%s: %d diagnostics" src (List.length ds))

let args s = match (expr_of s).e with EApp (_, a) -> a | _ -> failwith "not an application"
let lbl (e : expr) = match e.e with ELabel (l, x) -> Some (l, x) | _ -> None

let init () =
  Run.register "labels parse: fn parameters" (fun () ->
    match prog "(fn f ((~a : int) (?b : int) (?c : int = 3) ()) : int a)" with
    | [ { t = Fn { params = [ _; _; _; (u, ut) ]; labels; _ }; _ } ], [] ->
        (match labels with
         | [ PLabelled "a"; POptional ("b", None); POptional ("c", Some { e = ELit (LInt 3); _ }); PNone ] -> ()
         | _ -> failwith "labels");
        Run.eq ~show:Fun.id u.name "()";
        Run.eq ut (TName ([], "unit", []))
    | _ -> failwith "shape");

  Run.register "labels parse: call-site labels" (fun () ->
    (match args "(f ~a:1 ?b:(Some 2) ~c x)" with
     | [ a; b; c; x ] ->
         (match lbl a with Some (ALabelled "a", { e = ELit (LInt 1); _ }) -> () | _ -> failwith "~a:1");
         (match lbl b with Some (AOptional "b", { e = ECtor (_, "Some", [ _ ]); _ }) -> () | _ -> failwith "?b:");
         (match lbl c with Some (ALabelled "c", { e = EVar (_, { name = "c"; _ }); _ }) -> () | _ -> failwith "pun ~c");
         (match x.e with EVar (_, { name = "x"; _ }) -> () | _ -> failwith "x")
     | _ -> failwith "arity");
    (match args "(f ?b)" with
     | [ b ] -> (match lbl b with Some (AOptional "b", { e = EVar (_, { name = "b"; _ }); _ }) -> () | _ -> failwith "?b pun")
     | _ -> failwith "arity");
    (match args "(f ~a: 1)" with
     | [ a ] -> (match lbl a with Some (ALabelled "a", { e = ELit (LInt 1); _ }) -> () | _ -> failwith "space")
     | _ -> failwith "arity");
    (match args "(f ~a:(g y))" with
     | [ a ] -> (match lbl a with Some (ALabelled "a", { e = EApp _; _ }) -> () | _ -> failwith "list")
     | _ -> failwith "arity"));

  Run.register "labels parse: labelled arrows at any depth" (fun () ->
    (match prog "(val f : (-> (~a : int) (?b : int) (-> (~c : int) int) int) 0)" with
     | [ { t = Val { ty = TArrow ([ (Some "~a", _); (Some "?b", _); (None, TArrow ([ (Some "~c", _) ], _)) ], _); _ }; _ } ], [] -> ()
     | _ -> failwith "nested arrow");
    (match Nl.Nli.parse ~file:"l.nli" "(val f : (-> (~a : int) (?b : int) (-> (~c : int) int) int))" with
     | Ok [ _ ] -> ()
     | _ -> failwith "nli");
    (match Nl.Core_parse.val_ty (List.hd (Nl.Reader.read_string ~file:"t" "(-> (~a : int) (-> (~c : int) int) int)").tops).form with
     | Ok _ -> ()
     | Error _ -> failwith "val_ty");
    match prog "(type t (record (r : (-> (~location : string) string))))" with
    | [ _ ], [] -> ()
    | _ -> failwith "record field");

  Run.register "labels parse: lambda and letrec parameters" (fun () ->
    (match (expr_of "(lambda (~a (?b : int) ()) a)").e with
     | ELambda ([ (a, None); (b, Some _); (u, Some _) ], [ PLabelled "a"; POptional ("b", None); PNone ], _) ->
         Run.eq ~show:Fun.id (a.name ^ b.name ^ u.name) "ab()"
     | _ -> failwith "lambda");
    match (expr_of "(letrec ((g (~a (?b : int) ()) a)) g)").e with
    | ELetrec ([ (_, [ _; _; _ ], [ PLabelled "a"; POptional ("b", None); PNone ], _) ], _) -> ()
    | _ -> failwith "letrec");

  Run.register "labels parse: diagnostics" (fun () ->
    let pos = "a labelled or optional parameter is allowed only on a `fn`, `lambda` or `letrec` parameter or in an arrow type" in
    List.iter (fun src -> Run.eq ~show:Fun.id (diag src) pos)
      [ "(measure m ((~x : int)) : int x)"; "(pred p ((~x : int)) (> x 0))"; "(qualifier q ((?x : int)) (> x 0))";
        "(lemma l ((~x : int)) (ensures (> x 0)) ())"; "(sig S (lemma l ((~x : int)) (ensures (> x 0))))";
        "(sig S (invariant ((~x : int)) true))"; "(type t (gadt (C ((~x : int)) t)))" ];
    Run.eq ~show:Fun.id (diag "(val v : int (lambda ((?b : int = 3)) b))") "a default needs a named function; a `lambda` or `letrec` parameter has none";
    Run.eq ~show:Fun.id (diag "(fn f ((?b : int = (+ 1 2))) : int b)") "a default must be an atom: a literal, `[]`, a nullary constructor, `()` or a variable";
    ignore (Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" "(fn f ((?a : (list int) = []) ()) : int (List.length a))").tops);
    let lab = "`~a:` labels an argument; write it inside the call: (f ~a:e)" in
    List.iter (fun src -> Run.eq ~show:Fun.id (diag src) lab)
      [ "(val v : int [~a:1])"; "(val v : int (let ((~a 1)) a))"; "(val v : int (~a:1 2))" ];
    Run.eq ~show:Fun.id (diag "(val v : int (f ~a:))") "`~a:` needs an argument";
    Run.eq ~show:Fun.id (diag "(val v : int (f ~a:1 ~a:2))") "label `~a` given twice";
    Run.eq ~show:Fun.id (diag "(fn f ((~a : int) (~a : int)) : int a)") "label `~a` given twice";
    Run.eq ~show:Fun.id (diag "(fn f ((~a-b : int)) : int 1)")
      "the label `~a-b` is not an OCaml label: write a lowercase identifier that is not an OCaml keyword");

  Run.register "labels: _ binder strips the label" (fun () ->
    match prog "(fn f ((~_sw : int) (x : int)) : int x)" with
    | [ { t = Fn { params = [ (b, _); _ ]; labels = [ PLabelled "sw"; PNone ]; _ }; _ } ], [] -> Run.eq ~show:Fun.id b.name "_sw"
    | _ -> failwith "shape");

  Run.register "labels: ~_ refused" (fun () ->
    Run.eq ~show:Fun.id (diag "(fn f ((~_ : int)) : int 1)") "a labelled parameter needs a name after `_`");

  Run.register "labels: ~_type refused" (fun () ->
    Run.eq ~show:Fun.id (diag "(fn f ((~_type : int)) : int 1)")
      "the label `~type` is not an OCaml label: write a lowercase identifier that is not an OCaml keyword")
