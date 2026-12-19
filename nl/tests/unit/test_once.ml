(* once declarations, Ty.once, the .nli attributes, (affine ..)/(borrow ..), once/in-container,
   type/once-mismatch, expand/derive-once, parse/reserved. *)

let show = String.concat ","
let errors src = List.map Nl.Diag.code (List.filter Nl.Diag.is_error (Testlib.diags src))
(* the declaration tests' programs leave their once parameters unused, so [clean] ignores once/dropped (a
   warning), which the pass tests check *)
let clean src = Run.eq ~show (List.filter (fun c -> c <> "once/dropped") (Testlib.codes src)) []
let refused code src = Run.eq ~show (errors src) [ code ]
let prog s = Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" s).tops
let conn = "(type (conn s) once (record (raw : int)))\n"

(* the diagnostics of [src] checked as [t.nl] in a fresh directory holding [x.nli], imported as X *)
let with_nli nli src =
  let d = Testlib.temp_dir "nl-once" "" in
  Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
  let ds = snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") ("(import X (ocaml \"x.nli\"))\n" ^ src)) in
  List.map Nl.Diag.code (List.filter Nl.Diag.is_error ds)

let nli_codes src = match Nl.Nli.parse ~file:"x.nli" src with Ok _ -> [] | Error ds -> List.map Nl.Diag.code ds

let nli_items ?prelude src =
  match Nl.Nli.parse ?prelude ~file:"x.nli" src with Ok is -> is | Error ds -> failwith (show (List.map Nl.Diag.code ds))

let init_decl () =
  Run.register "once: record parses" (fun () ->
    (match fst (prog conn) with
    | [ { t = Type [ d ]; _ } ] -> Run.eq d.Nl.Ast.tonce true
    | _ -> failwith "shape");
    (match fst (prog "(type t (lint-allow bool-pair \"r\") once (record (a : bool) (b : bool)))") with
    | [ { t = Type [ d ]; _ } ] -> Run.eq (d.tonce, List.length d.tallow) (true, 1)
    | _ -> failwith "shape");
    (match fst (prog "(type t int)") with [ { t = Type [ d ]; _ } ] -> Run.eq d.tonce false | _ -> failwith "shape");
    clean conn;
    clean "(type (door s) once (gadt (Shut () (door int)) (Open () (door bool))))";
    clean "(type tok once (| (Tok int)))";
    (* the and-group member *)
    clean "(type a (| (A int)) (and b once (| (B a))))");

  Run.register "once: sig abstract" (fun () ->
    (match fst (prog "(sig S (type (conn s) once) (type t once sendable) (type u))") with
    | [ { t = Sig { items = [ SType (_, [ "s" ], None, a); SType (_, [], None, b); SType (_, [], None, c) ]; _ }; _ } ] ->
        Run.eq (a.sonce, b.sonce, b.tsendable, c.sonce) (true, true, true, false)
    | _ -> failwith "shape");
    let m def = "(val zz : int 0)\n(module M (sig (type (conn s) once) (val mk : (-> int (conn s)))) " ^ def ^ " (fn mk ((n : int)) : (conn s) {raw n}))" in
    clean (m "(type (conn s) once (record (raw : int)))");
    refused "type/once-mismatch" (m "(type (conn s) (record (raw : int)))");
    (* and vice versa: a once definition behind a plain sig type *)
    refused "type/once-mismatch"
      "(val zz : int 0)\n(module M (sig (type (conn s)) (val mk : (-> int (conn s)))) (type (conn s) once (record (raw : int))) (fn mk ((n : int)) : (conn s) {raw n}))";
    (* the sig's own once type is once where the sig is written *)
    refused "once/in-container" "(val zz : int 0)\n(sig S (type conn once) (val all : (-> unit (list conn))))");

  Run.register "once: nli opaque" (fun () ->
    (match nli_items "(type conn opaque once)\n(type cx opaque once (shim \"Pg.t\"))\n(type order once (record (id : int)))\n" with
    | [ NType { attrs = a; def = None; _ }; NType { attrs = b; _ }; NType { attrs = c; def = Some _; _ } ] ->
        Run.eq (a, List.mem Nl.Nli.Once b, c) ([ Nl.Nli.Once ], true, [ Nl.Nli.Once ])
    | _ -> failwith "shape");
    Run.eq ~show (nli_codes "(type conn opaque sendable once)") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(type conn opaque (shim \"Pg.t\") once)") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(val v : int once)") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(type (conn once) opaque)") [ "parse/reserved" ];
    (* the file's once types in containers *)
    Run.eq ~show (nli_codes "(type conn opaque once)\n(val all : (-> unit (list conn)))") [ "once/in-container" ];
    Run.eq ~show (nli_codes "(type conn opaque once)\n(type pool (record (c : conn)))") [ "once/in-container" ];
    Run.eq ~show (nli_codes "(type conn opaque once)\n(val open : (-> string (result conn string)))") [];
    (* imported: the type is once in the importing file *)
    Run.eq ~show (with_nli "(type conn opaque once)\n" "(fn f ((c : X.conn)) : (list X.conn) [])") [ "once/in-container" ];
    Run.eq ~show (with_nli "(type conn opaque once)\n" "(fn f ((c : X.conn)) : (option X.conn) None)") []);

  Run.register "once: in-container decl" (fun () ->
    let p = "(type conn once (record (raw : int)))\n" in
    refused "once/in-container" (p ^ "(type bag (record (cs : (list conn))))");
    clean (p ^ "(type bag once (record (c : conn)))");
    refused "once/in-container" (p ^ "(type bag (record (c : conn)))");
    refused "once/in-container" (p ^ "(type bag (| (B conn)))");
    refused "once/in-container" (p ^ "(type bag (| (B (option conn))))");
    (* an alias is what it names: no holder *)
    clean (p ^ "(type bag conn)");
    refused "once/in-container" (p ^ "(type (g a) (gadt (G ((c : conn)) (g int))))");
    (* a mutable field of any record *)
    refused "once/in-container" (p ^ "(type bag once (record (mutable c : conn)))");
    (* written types *)
    clean (p ^ "(fn f ((a : (option conn)) (b : (result conn string)) (c : (tuple conn int)) (d : (result int conn))) : int 1)");
    List.iter
      (fun t -> refused "once/in-container" (p ^ Printf.sprintf "(fn f ((a : %s)) : int 1)" t))
      [ "(ref conn)"; "(array conn)"; "(mutex conn)"; "(iarray conn)"; "(atomic conn)"; "(list (option conn))"; "(Hashtbl.t string conn)" ];
    refused "once/in-container" (p ^ "(fn f ((u : unit)) : (list conn) [])");
    refused "once/in-container" (p ^ "(val v : (list conn) [])");
    (* a user parametric type, unless itself once *)
    refused "once/in-container" (p ^ "(type (box a) (record (v : a)))\n(fn f ((b : (box conn))) : int 1)");
    clean (p ^ "(type (box a) once (record (v : a)))\n(fn f ((b : (box conn))) : int 1)");
    (* annotations *)
    refused "once/in-container" (p ^ "(fn f ((u : unit)) : int (let ((x (: [] (list conn)))) 1))");
    (* an (affine a) fn's a is once in its signature *)
    refused "once/in-container" "(fn f ((xs : (list a))) : int (affine a) 1)";
    clean "(fn f ((xs : (list a))) : int 1)");

  Run.register "once: alias expansion" (fun () ->
    let p = "(type conn once (record (raw : int)))\n" in
    let errs src = List.sort_uniq compare (errors src) in
    let refused1 code src = Run.eq ~show (errs src) [ code ] in
    (* a parametric alias of a holder: decided on the expansion *)
    refused1 "once/in-container" (p ^ "(type (h a) (list a))\n(fn f ((x : (h conn))) : (h conn) x)");
    clean (p ^ "(type (h a) (option a))\n(fn f ((x : (h conn))) : (h conn) x)");
    clean (p ^ "(type (h a) (tuple a int))\n(fn f ((x : (h conn))) : int 1)");
    (* once on an alias only when what it names is once *)
    clean (p ^ "(type c2 once conn)\n(fn f ((x : c2)) : (option c2) (Some x))");
    refused1 "type/once-mismatch" "(type x once int)";
    refused1 "type/once-mismatch" "(type (h a) once (list a))";
    Run.eq ~show (errs (p ^ "(type (h a) once (list a))\n(fn f ((x : (h conn))) : int 1)")) [ "once/in-container"; "type/once-mismatch" ];
    (* an alias of a once type inside a record is the once type *)
    refused "once/in-container" (p ^ "(type c2 conn)\n(type bag (record (c : c2)))");
    refused "once/in-container" (p ^ "(type c2 conn)\n(fn f ((u : unit)) : (list c2) [])");
    (* the .nli side: the file's aliases expand, the importer's too *)
    Run.eq ~show (nli_codes "(type (h a) once (list a))") [ "type/once-mismatch" ];
    Run.eq ~show (nli_codes "(type conn opaque once)\n(type c2 once conn)\n(val f : (-> c2 c2))") [];
    Run.eq ~show (nli_codes "(type conn opaque once)\n(type (h a) (list a))\n(val f : (-> (h conn) unit))") [ "once/in-container" ];
    Run.eq ~show (List.sort_uniq compare (with_nli "(type conn opaque once)\n(type (h a) (list a))\n" "(fn f ((c : (X.h X.conn))) : int 1)"))
      [ "once/in-container" ];
    Run.eq ~show (with_nli "(type conn opaque once)\n(type (h a) (option a))\n" "(fn f ((c : (X.h X.conn))) : int 1)") []);

  Run.register "once: rows pass through" (fun () ->
    let p = "(type conn once (record (raw : int)))\n" in
    (* a standalone (| ..) is no type; the row is the result's error *)
    Run.eq ~show (errors (p ^ "(fn f ((c : conn)) : (result int (| (Busy conn))) (Ok 1))")) [];
    refused "once/in-container" (p ^ "(fn f ((u : unit)) : (list (result int (| (Busy conn)))) [])");
    let c = Nl.Ty.TCon ({ modpath = []; name = "conn" }, []) in
    let decl (q : Nl.Ty.path) = q.name = "conn" in
    let row tags = Nl.Ty.TRow { tags; rest = Closed } in
    Run.eq (Nl.Ty.once ~decl ~affine:(fun _ -> false) (Nl.Ty.result_ Nl.Ty.int_ (row [ ("Busy", Some c) ]))) true;
    Run.eq (Nl.Ty.once ~decl ~affine:(fun _ -> false) (Nl.Ty.result_ Nl.Ty.int_ (row [ ("Busy", Some Nl.Ty.int_); ("Idle", None) ]))) false;
    let env = Nl.Env.empty_module ~parent:None [] in
    Nl.Env.add_type env "conn" { tshim = None; tpath = { modpath = []; name = "conn" }; tparams = []; tdef = `Abstract; tphantom = []; tonce = true; ttarget = None };
    Run.eq (Nl.Env.once env (Nl.Ty.result_ Nl.Ty.int_ (row [ ("Busy", Some c) ]))) true);

  Run.register "once: sig val affine" (fun () ->
    refused "once/in-container" "(val zz : int 0)\n(sig S (val f : (-> a (list a)) (affine a)))";
    clean "(val zz : int 0)\n(sig S (val f : (-> a (list a))))";
    clean "(val zz : int 0)\n(sig S (val f : (-> a (option a)) (affine a)))");

  Run.register "once: written arrow maps affine names at a call site" (fun () ->
    let env_of src =
      let tops, ds = prog src in
      if ds <> [] then failwith (show (List.map Nl.Diag.code ds));
      let ctx = Nl.Infer.make_ctx ~file:"t.nl" ~src ~module_name:"T" () in
      ignore (Nl.Infer_top.infer_tops ctx tops);
      ctx.env
    in
    let affine_ids env path n =
      let v = Option.get (Nl.Env.lookup_value env { name = n; mark = None; loc = Nl.Loc.dummy; ipath = [] } path) in
      let w = match v.wty with Some w -> w | None -> failwith ("no wty for " ^ n) in
      let names = Nl.Env.written_vars [ (w, v.scheme.body) ] in
      ( v.scheme.vars,
        List.filter_map
          (fun a -> match Option.map Nl.Ty.repr (List.assoc_opt a names) with Some (Nl.Ty.TVar { contents = Unbound (id, _) }) -> Some id | _ -> None)
          (Nl.Env.affine v),
        Nl.Env.borrow v )
    in
    let env = env_of "(fn id ((x : a) (c : int)) : a (affine a) (borrow c) x)\n(fn k ((x : a) (y : b)) : b (affine b) y)" in
    (match affine_ids env [] "id" with
    | [ v ], [ a ], [ "c" ] -> Run.eq a v
    | _ -> failwith "id");
    (match affine_ids env [] "k" with
    | [ _; vb ], [ b ], [] -> Run.eq b vb
    | _ -> failwith "k");
    (* through a sealing sig and a functor parameter: the sig's written type *)
    let env = env_of "(val zz : int 0)\n(module M (sig (val id : (-> a a) (affine a))) (fn id ((x : a)) : a (affine a) x))" in
    (match affine_ids env [ "M" ] "id" with [ v ], [ a ], [] -> Run.eq a v | _ -> failwith "M.id"));

  Run.register "once: functor once mismatch" (fun () ->
    let f s = "(val zz : int 0)\n(sig S " ^ s ^ " (val mk : (-> int t)))\n(functor F ((X : S)) (val z : int 0))\n" in
    let a once = Printf.sprintf "(module A (type t %s(record (v : int))) (fn mk ((n : int)) : t {v n}))\n(module B (F A))" (if once then "once " else "") in
    clean (f "(type t once)" ^ a true);
    clean (f "(type t)" ^ a false);
    refused "type/once-mismatch" (f "(type t once)" ^ a false);
    refused "type/once-mismatch" (f "(type t)" ^ a true);
    (* the parameter's once type is once in the functor body *)
    refused "once/in-container" "(val zz : int 0)\n(sig S (type t once))\n(functor F ((X : S)) (fn f ((u : unit)) : (list X.t) []))");

  Run.register "once: derive refused" (fun () ->
    refused "expand/derive-once" "(type tok once (| (Tok int)) (derive show))";
    refused "expand/derive-once" "(type tok once (record (n : int)) (derive eq compare))";
    (* the group's derivers reach the once member *)
    refused "expand/derive-once" "(type a (| (A int)) (derive show) (and b once (| (B int))))";
    clean "(type tok (| (Tok int)) (derive show))";
    (* sig items (08 §3.4) *)
    refused "expand/derive-once" "(val zz : int 0)\n(sig S (type t once (derive show)))";
    refused "expand/derive-once" "(val zz : int 0)\n(sig S (type t once (record (n : int)) (derive eq)))";
    clean "(val zz : int 0)\n(sig S (type t (derive show)))");

  Run.register "once: reserved tyvar" (fun () ->
    refused "parse/reserved" "(type (t once) (list once))";
    refused "parse/reserved" "(type once int)";
    refused "parse/reserved" "(type t once)";
    refused "parse/reserved" "(val zz : int 0)\n(sig S (type (t once)))";
    refused "parse/bad-form" "(type t once once (record (a : int)))");

  Run.register "once: affine borrow parse" (fun () ->
    (match fst (prog "(fn f ((x : a)) : a (affine a) x)\n(fn g ((c : int) (d : int)) : int (borrow c d) 1)") with
    | [ { t = Fn { attrs = [ Affine [ "a" ] ]; _ }; _ }; { t = Fn { attrs = [ Borrow [ "c"; "d" ] ]; _ }; _ } ] -> ()
    | _ -> failwith "shape");
    clean "(fn f ((x : a)) : a (affine a) x)";
    clean (conn ^ "(fn g ((c : (conn int))) : int (borrow c) 1)");
    refused "parse/bad-form" "(fn g ((c : int)) : int (borrow zz) 1)";
    refused "parse/bad-form" "(fn f ((x : a)) : a (affine b) x)";
    refused "parse/bad-form" "(fn g ((c : int)) : int (borrow c c) 1)";
    refused "parse/bad-form" "(fn g ((c : int)) : int (borrow c) (borrow c) 1)";
    refused "parse/bad-form" "(fn g ((c : int)) : int (borrow) 1)";
    (* the typed fn carries them, and so does its value *)
    let f = Testlib.tast_file ~name:"t" "(fn f ((x : a) (c : int)) : a (affine a) (borrow c) x)" in
    (match f.tops with
    | [ TFn [ fn ] ] -> Run.eq fn.attrs [ Nl.Ast.Affine [ "a" ]; Nl.Ast.Borrow [ "c" ] ]
    | _ -> failwith "shape");
    (* sig vals: after the type, beside (lint-allow ..) *)
    (match fst (prog "(sig S (val f : (-> (x : a) (c : int) a) (affine a) (borrow c)))") with
    | [ { t = Sig { items = [ SVal (_, _, [], [ Affine [ "a" ]; Borrow [ "c" ] ]) ]; _ }; _ } ] -> ()
    | _ -> failwith "shape");
    Run.eq ~show (List.map Nl.Diag.code (snd (prog "(sig S (val f : (-> (x : int) int) (borrow y)))"))) [ "parse/bad-form" ]);

  Run.register "once: nli affine borrow" (fun () ->
    (match nli_items "(val with-c : (-> (p : int) (-> int a) a) (pure) (affine a) (borrow p) (audit \"r\"))" with
    | [ NVal { attrs; _ } ] -> Run.eq attrs [ Nl.Nli.Pure; Affine [ "a" ]; Borrow [ "p" ]; Audit "r" ]
    | _ -> failwith "shape");
    (* a user .nli needs the audit; the prelude does not *)
    Run.eq ~show (nli_codes "(val id : (-> a a) (affine a))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(val id : (-> (x : a) a) (borrow x))") [ "parse/bad-form" ];
    ignore (nli_items ~prelude:true "(val id : (-> a a) (affine a))");
    (* order: after (pure), before sendable *)
    Run.eq ~show (nli_codes "(val id : (-> a a) (affine a) (pure) (audit \"r\"))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(val id : (-> (x : a) a) (borrow x) (affine a) (audit \"r\"))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(val id : (-> a a) (affine b) (audit \"r\"))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(type t opaque (affine a))") [ "parse/bad-form" ];
    (* Env exposes them, with the written variables' scheme cells *)
    let root = Nl.Env.new_modenv () in
    Nl.Env.load_nli ~origin:(`Import "x.nli") ~modpath:[ "X" ] root
      (nli_items "(val with-c : (-> (p : int) (-> int a) a) (affine a) (borrow p) (audit \"r\"))");
    let v = Hashtbl.find root.values "with-c" in
    Run.eq (Nl.Env.affine v, Nl.Env.borrow v) ([ "a" ], [ "p" ]);
    (match Nl.Env.written_vars [ (Option.get v.wty, v.scheme.body) ] with
    | [ ("a", Nl.Ty.TVar { contents = Unbound (id, _) }) ] -> Run.eq (List.mem id v.scheme.vars) true
    | _ -> failwith "written_vars"));

  Run.register "once: Ty.once predicate" (fun () ->
    let p n : Nl.Ty.path = { modpath = []; name = n } in
    let c = Nl.Ty.TCon (p "conn", []) in
    let decl (q : Nl.Ty.path) = q = p "conn" in
    let once ?(affine = fun _ -> false) t = Nl.Ty.once ~decl ~affine t in
    Run.eq (once c) true;
    Run.eq (once (Nl.Ty.TCon (p "option", [ c ]))) true;
    Run.eq (once (Nl.Ty.TCon (p "result", [ Nl.Ty.int_; c ]))) true;
    Run.eq (once (Nl.Ty.TTuple [ Nl.Ty.int_; c ])) true;
    Run.eq (once (Nl.Ty.TCon ({ modpath = [ "Outcome" ]; name = "t" }, [ c; Nl.Ty.string_ ]))) true;
    Run.eq (once (Nl.Ty.TCon ({ modpath = [ "Outcome" ]; name = "t" }, [ Nl.Ty.int_; Nl.Ty.string_ ]))) false;
    Run.eq (once (Nl.Ty.TCon (p "list", [ c ]))) false;
    Run.eq (once (Nl.Ty.TArrow (Nolabel, c, c))) false;
    Run.eq (once Nl.Ty.int_) false;
    let v = Nl.Ty.fresh_var 1 in
    let r = match v with Nl.Ty.TVar r -> r | _ -> assert false in
    Run.eq (once v) false;
    Run.eq (once ~affine:(fun r' -> r' == r) (Nl.Ty.TCon (p "option", [ v ]))) true;
    (* Env.type_once / Env.once: by the declaration's tonce *)
    let env = Nl.Env.empty_module ~parent:None [] in
    Nl.Env.add_type env "conn" { tshim = None; tpath = p "conn"; tparams = []; tdef = `Abstract; tphantom = []; tonce = true; ttarget = None };
    Nl.Env.add_type env "plain" { tshim = None; tpath = p "plain"; tparams = []; tdef = `Abstract; tphantom = []; tonce = false; ttarget = None };
    Run.eq (Nl.Env.type_once env (p "conn"), Nl.Env.type_once env (p "plain"), Nl.Env.type_once env (p "nope")) (true, false, false);
    Run.eq (Nl.Env.once env (Nl.Ty.TCon (p "option", [ c ])), Nl.Env.once env (Nl.Ty.TCon (p "list", [ c ]))) (true, false);
    Run.eq (Nl.Env.once ~affine:[ r ] env v) true;
    (* a user declaration is once by its path, and Tast lists it *)
    let f = Testlib.tast_file ~name:"t" (conn ^ "(module M (type tok once (| (Tok int))) (type plain int))") in
    Run.eq ~show:(fun ps -> show (List.map Nl.Ty.path_to_string ps)) f.once_types [ p "conn"; { modpath = [ "M" ]; name = "tok" } ])

(* ---------- the Once pass ---------- *)

let base =
  "(type conn once (record (n : int)))\n(type err (| (Db string)))\n(fn mk ((n : int)) : conn {n n})\n"
  ^ "(fn close ((c : conn)) : unit (let ((_ c)) ()))\n(fn quota ((c : conn)) : int (borrow c) (. c n))\n"

(* the diagnostics of [base ^ src] whose code is [code] *)
let with_code code src = List.filter (fun (d : Nl.Diag.t) -> d.code = code) (Testlib.diags (base ^ src))
let codes_of src = Testlib.codes (base ^ src)
let ok src = Run.eq ~show (codes_of src) []
let only code src = Run.eq ~show (codes_of src) [ code ]

(* line:col of the [nth] (0-based) occurrence of [sub] in [base ^ src] *)
let pos ?(nth = 0) src sub =
  let s = base ^ src in
  let n = String.length sub in
  let rec find i k = if String.sub s i n = sub then if k = 0 then i else find (i + 1) (k - 1) else find (i + 1) k in
  let off = find 0 nth in
  let line = ref 1 and col = ref 1 in
  String.iteri (fun i c -> if i < off then if c = '\n' then (incr line; col := 1) else incr col) s;
  (!line, !col)

let lc (l, c) = Printf.sprintf "%d:%d" l c
let at (d : Nl.Diag.t) = (d.primary.span.start.line, d.primary.span.start.col)
let secs (d : Nl.Diag.t) = List.map (fun ((si : Nl.Diag.span_info), _) -> (si.span.start.line, si.span.start.col)) d.secondary

let one code src =
  match with_code code src with
  | [ d ] -> d
  | ds -> failwith (Printf.sprintf "expected one %s, got %d: %s" code (List.length ds) (show (codes_of src)))

let init_pass () =
  Run.register "once: reused_do" (fun () ->
    let src = "(fn f ((c : conn)) : unit (do (close c) (close c)))" in
    only "once/reused" src;
    let d = one "once/reused" src in
    let first = pos src "c) (close c)" and second = pos src "c)))" in
    Run.eq ~show:lc (at d) second;
    Run.eq ~show:(fun l -> show (List.map lc l)) (secs d) [ first ];
    Run.eq d.message (Printf.sprintf "`c` was consumed at %s; used again here" (lc first)));

  Run.register "once: reused_after_match" (fun () ->
    (* consumed in one arm, read (borrowed) after the match: Maybe *)
    let src = "(fn f ((x : (option int)) (c : conn)) : int (let ((_ (match x ((Some _) (close c)) (None ())))) (quota c)))" in
    let d = one "once/reused" src in
    let arm = pos src "c)) (None" in
    Run.eq ~show:lc (at d) (pos src "c)))");
    Run.eq d.message (Printf.sprintf "`c` may already be consumed (arm at %s)" (lc arm));
    Run.eq ~show:(fun l -> show (List.map lc l)) (secs d) [ arm ]);

  Run.register "once: reused_in_do" (fun () ->
    (* through let? into a do whose later statement reads it after a consume *)
    let src =
      "(fn charge ((n : int)) : (result conn err) (Ok (mk n)))\n"
      ^ "(fn f ((n : int)) : (result unit err) (let? ((ch (charge n))) (do (close ch) (let ((_ (quota ch))) ()) (Ok ()))))"
    in
    Run.eq ~show (codes_of src) [ "once/reused" ];
    let d = one "once/reused" src in
    Run.eq ~show:lc (at d) (pos src "ch))) ()");
    Run.eq ~show:(fun l -> show (List.map lc l)) (secs d) [ pos src "ch) (let" ]);

  Run.register "once: branches_ok" (fun () ->
    ok "(fn f ((b : bool) (c : conn)) : unit (if b (close c) (close c)))";
    ok "(fn f ((x : (option int)) (c : conn)) : unit (match x ((Some _) (close c)) (None (close c))))";
    (* one arm only: dropped on the other path, named *)
    let src = "(fn f ((b : bool) (c : conn)) : unit (if b (close c) ()))" in
    only "once/dropped" src;
    let d = one "once/dropped" src in
    Run.eq d.severity Nl.Diag.Warning;
    Run.contains d.message (Printf.sprintf "dropped on the path at %s" (lc (let l, c = pos src "c) ()))" in (l, c + 3)))));

  Run.register "once: letq_error_path_drop" (fun () ->
    let pre =
      "(fn charge ((n : int)) : (result conn err) (Ok (mk n)))\n(fn write ((n : int)) : (result unit err) (Ok ()))\n"
    in
    let src = pre ^ "(fn pay ((n : int)) : (result unit err) (let? ((ch (charge n)) (_ (write n))) (Ok (close ch))))" in
    only "once/dropped" src;
    let d = one "once/dropped" src in
    let w = pos src "(write n)))" in
    Run.eq ~show:lc (at d) w;
    Run.eq d.message
      (Printf.sprintf "`ch` is dropped on the Error path of `let?` at %s; match the result and consume `ch` in both arms, or bind it to `_`" (lc w));
    Run.eq ~show:(fun l -> show (List.map lc l)) (secs d) [ pos src "ch (charge n)) (_" ];
    (* Matching the write and consuming ch in both arms passes. *)
    ok
      (pre
     ^ "(fn pay ((n : int)) : (result unit err) (let? ((ch (charge n))) (match (write n) ((Ok _) (Ok (close ch))) ((Error e) (do (close ch) (Error e))))))"));

  Run.register "once: explicit_drop" (fun () ->
    ok "(fn f ((c : conn)) : int (let ((_ c)) 1))";
    ok "(fn g ((_c : conn)) : int 1)";
    (* never consumed: dropped, at the parameter *)
    let src = "(fn h ((c : conn)) : int 1)" in
    only "once/dropped" src;
    Run.eq ~show:lc (at (one "once/dropped" src)) (pos src "c : conn)) : int 1"));

  Run.register "once: captured_lambda" (fun () ->
    only "once/captured" "(fn f ((c : conn)) : (-> unit unit) (lambda ((u : unit)) (close c)))";
    only "once/captured" "(fn f ((c : conn)) : int (letrec ((go ((i : int)) (let ((_ (quota c))) i))) (go 1)))";
    (* a lambda's own once parameter is fine *)
    ok "(fn f ((u : unit)) : (-> conn unit) (lambda ((c : conn)) (close c)))");

  Run.register "once: partial_app" (fun () ->
    let pre = "(fn send ((c : conn) (n : int)) : conn (let ((_ n)) c))\n" in
    only "once/partial" (pre ^ "(fn f ((c : conn)) : unit (let ((g (send c))) (close (g 1))))");
    ok (pre ^ "(fn f ((c : conn)) : unit (close (send c 1)))");
    (* a borrowed read in a partial application *)
    only "once/partial" "(fn rd ((c : conn) (n : int)) : int (borrow c) n)\n(fn f ((c : conn)) : unit (let ((g (rd c))) (do (close c) (let ((_ (g 1))) ()))))");

  Run.register "once: list_literal" (fun () ->
    only "once/in-container" "(fn f ((c : conn)) : int (let ((_ [c])) 1))";
    only "once/in-container" "(fn f ((c : conn)) : int (let ((_ (:: c []))) 1))";
    only "once/in-container" "(fn f ((c : conn)) : int (let ((_ (ref c))) 1))";
    (* a non-once polymorphic variant *)
    only "once/in-container" "(type (box a) (| (Box a)))\n(fn f ((c : conn)) : int (let ((_ (Box c))) 1))";
    (* pass-through holders *)
    ok "(fn f ((c : conn)) : (option conn) (Some c))";
    ok "(fn f ((c : conn)) : (tuple conn int) (tuple c 1))");

  Run.register "once: guard_consume" (fun () ->
    only "once/guard" "(fn f ((x : (option int)) (c : conn)) : unit (match x ((Some y) (when (do (close c) true)) (close c)) (_ (close c))))";
    ok "(fn f ((x : (option int)) (c : conn)) : unit (match x ((Some y) (when (> (quota c) y)) (close c)) (_ (close c))))");

  Run.register "once: as_duplicate" (fun () ->
    Run.eq ~show (List.filter Nl.Diag.is_error (Testlib.diags (base ^ "(fn f ((x : (option conn))) : unit (match x ((as (Some c) o) (close c)) (None ())))")) |> List.map Nl.Diag.code)
      [ "once/as-duplicate" ];
    ok "(fn f ((x : (option int))) : int (match x ((as (Some c) o) c) (None 0)))");

  Run.register "once: compared" (fun () ->
    only "once/compared" "(fn f ((c : conn) (d : conn)) : bool (= c d))";
    only "once/compared" "(fn f ((c : conn) (d : conn)) : int (compare c d))";
    ok "(fn f ((c : conn) (d : conn)) : bool (let ((r (= (quota c) (quota d)))) (do (close c) (close d) r)))");

  Run.register "once: toplevel_val" (fun () ->
    only "once/toplevel" "(val top : conn (mk 1))";
    only "once/toplevel" "(val top : (option conn) None)";
    ok "(val top : int 1)");

  Run.register "once: borrow_ok" (fun () ->
    ok "(fn f ((c : conn)) : unit (let ((_ (quota c))) (close c)))";
    ok "(fn f ((c : conn)) : int (let ((q (quota c)) (r (quota c))) (do (close c) (+ q r))))";
    (* a borrowed parameter passed on to another borrowed parameter *)
    ok "(fn g ((c : conn)) : int (borrow c) (quota c))";
    (* labelled: borrowed by name *)
    ok "(fn lab ((~c : conn) (n : int)) : int (borrow c) (. c n))\n(fn f ((c : conn)) : unit (let ((_ (lab ~c:c 1))) (close c)))";
    (* a match on a borrowed parameter whose arms bind no once part *)
    ok "(fn g ((c : conn)) : int (borrow c) (match c ({n} n)))");

  Run.register "once: borrow_liveness" (fun () ->
    let src = "(fn f ((c : conn)) : int (do (close c) (quota c)))" in
    only "once/reused" src;
    Run.eq ~show:(fun l -> show (List.map lc l)) (secs (one "once/reused" src)) [ pos src "c) (quota" ];
    (* read and consumed in one call *)
    let src = "(fn rd ((c : conn) (u : unit)) : int (borrow c) (. c n))\n(fn f ((c : conn)) : int (rd c (close c)))" in
    only "once/reused" src;
    Run.eq ~show:lc (at (one "once/reused" src)) (pos src "c (close c)))");
    (* a non-binder once argument to a borrowed parameter is dropped *)
    only "once/dropped" "(fn f ((u : unit)) : int (quota (mk 1)))");

  Run.register "once: borrow_escape" (fun () ->
    only "once/borrow-escape" "(fn esc ((c : conn)) : conn (borrow c) c)";
    only "once/borrow-escape" "(fn esc ((c : conn)) : unit (borrow c) (close c))";
    only "once/borrow-escape" "(fn esc ((c : conn)) : (option conn) (borrow c) (Some c))";
    only "once/borrow-escape" "(fn esc ((x : (option conn))) : int (borrow x) (match x ((Some c) (quota c)) (None 0)))");

  Run.register "once: poly_refused" (fun () ->
    let src = "(fn f ((c : conn)) : bool (Option.is_some (Some c)))" in
    only "once/polymorphic" src;
    Run.eq (one "once/polymorphic" src).message "`Option.is_some` is not affine in `a`";
    ok "(fn id ((x : a)) : a (affine a) x)\n(fn f ((c : conn)) : unit (close (id c)))";
    let src = "(fn wrap ((x : a)) : (option a) (Some x))\n(fn f ((c : conn)) : (option conn) (wrap c))" in
    only "once/polymorphic" src;
    Run.eq (one "once/polymorphic" src).message "`wrap` is not affine in `a`";
    (* a bracket whose callback would return the handle *)
    only "once/polymorphic" "(fn with-c ((n : int) (k : (-> conn a))) : a (k (mk n)))\n(fn f ((u : unit)) : conn (with-c 1 (lambda ((c : conn)) c)))";
    (* through a sealing sig: the sig's (affine a) *)
    ok "(module M (sig (val id : (-> a a) (affine a))) (fn id ((x : a)) : a (affine a) x))\n(fn f ((c : conn)) : unit (close (M.id c)))");

  Run.register "once: affine_def_checked" (fun () ->
    (* stored in a tuple and returned: once/reused at the definition *)
    let src = "(fn dup ((x : a)) : (tuple (tuple a int) a) (affine a) (tuple (tuple x 1) x))" in
    only "once/reused" src;
    Run.eq ~show:lc (at (one "once/reused" src)) (pos src "x))");
    ok "(fn keep ((x : a)) : (tuple a int) (affine a) (tuple x 1))";
    (* without (affine a) a plain polymorphic fn may duplicate *)
    ok "(fn dup ((x : a)) : (tuple a a) (tuple x x))";
    (* a body annotation putting a in a container *)
    only "once/in-container" "(fn f ((x : a)) : int (affine a) (let ((_ (: [] (list a)))) (let ((_ x)) 1)))");

  Run.register "once: spec_terms_not_uses" (fun () ->
    ok "(fn f ((c : conn)) : unit (ensures (= (quota c) 1)) (close c))";
    ok "(fn f ((c : conn)) : unit (requires (> (quota c) 0)) (close c))";
    ok "(fn f ((c : conn)) : unit (do (assert (> (quota c) 0)) (close c)))");

  Run.register "once: todo_path_excluded" (fun () ->
    ok "(fn f ((b : bool) (c : conn)) : unit (if b (close c) (todo \"later\")))";
    ok "(fn f ((b : bool) (c : conn)) : unit (if b (close c) (unreachable)))";
    ok "(fn f ((c : conn)) : unit (todo \"later\"))");

  Run.register "once: gate_zero" (fun () ->
    Run.eq (Nl.Once.mentions (Testlib.tast_file ~name:"t" "(fn f ((x : int)) : int x)\n(fn g ((x : a)) : (tuple a a) (tuple x x))")) false;
    Run.eq (Nl.Once.mentions (Testlib.tast_file ~name:"t" conn)) true;
    Run.eq (Nl.Once.mentions (Testlib.tast_file ~name:"t" "(fn f ((x : a)) : a (affine a) x)")) true);

  Run.register "once: sig attrs equal definition" (fun () ->
    refused "type/once-mismatch" "(val zz : int 0)\n(module N (sig (val id : (-> a a))) (fn id ((x : a)) : a (affine a) x))";
    refused "type/once-mismatch" "(val zz : int 0)\n(module N (sig (val id : (-> a a) (affine a))) (fn id ((x : a)) : a x))";
    refused "type/once-mismatch" "(val zz : int 0)\n(module N (sig (val f : (-> (x : int) int) (borrow x))) (fn f ((x : int)) : int x))";
    clean "(val zz : int 0)\n(module N (sig (val f : (-> (x : int) int) (borrow x))) (fn f ((x : int)) : int (borrow x) x))");

  Run.register "once: held parameter at construction" (fun () ->
    (* a once record whose definition puts its parameter in a list *)
    only "once/in-container" "(type (w a) once (record (v : a) (l : (list a))))\n(fn f ((c : conn)) : (w conn) {v c l []})";
    ok "(type (w a) once (record (v : a) (l : (list a))))\n(fn f ((n : int)) : (w int) {v n l []})";
    ok "(type (w a) once (record (v : a) (k : int)))\n(fn f ((c : conn)) : (w conn) {v c k 1})");

  Run.register "once: functor parameter and nli vals" (fun () ->
    let fct body = "(sig S (type t once) (val peek : (-> (x : t) int) (borrow x)) (val fin : (-> t unit)))\n(functor F ((X : S)) " ^ body ^ ")" in
    ok (fct "(fn f ((c : X.t)) : unit (let ((_ (X.peek c))) (X.fin c)))");
    only "once/reused" (fct "(fn f ((c : X.t)) : int (do (X.fin c) (X.peek c)))");
    let nli = "(type conn opaque once)\n(val peek : (-> (c : conn) int) (borrow c) (audit \"reads\"))\n(val fin : (-> conn unit))\n(val wrap : (-> a (option a)))\n" in
    Run.eq ~show (with_nli nli "(fn f ((c : X.conn)) : unit (let ((_ (X.peek c))) (X.fin c)))") [];
    Run.eq ~show (with_nli nli "(fn f ((c : X.conn)) : int (do (X.fin c) (X.peek c)))") [ "once/reused" ];
    Run.eq ~show (with_nli nli "(fn f ((c : X.conn)) : (option X.conn) (X.wrap c))") [ "once/polymorphic" ]);

  Run.register "once: messages fit" (fun () ->
    List.iter
      (fun src -> List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 then failwith d.message) (Testlib.diags (base ^ src)))
      [ "(fn esc ((c : conn)) : conn (borrow c) c)"; "(fn f ((c : conn)) : int (let ((_ [c])) 1))"; "(fn h ((c : conn)) : int 1)" ])

(* the diagnostics of [src] checked beside [x.nli] (as [with_nli]) *)
let with_nli_diags nli src =
  let d = Testlib.temp_dir "nl-once" "" in
  Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
  snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") ("(import X (ocaml \"x.nli\"))\n" ^ src))

let sites = fun l -> show (List.map lc l)

let init_polymorphism () =
  Run.register "once: local let-polymorphism" (fun () ->
    let dup_lambda = "(fn f ((c : conn)) : unit (let ((g (lambda (x) (tuple x x)))) (match (g c) ((tuple a b) (do (close a) (close b))))))" in
    only "once/polymorphic" dup_lambda;
    let d = one "once/polymorphic" dup_lambda in
    Run.eq ~show:lc (at d) (pos dup_lambda "g c)");
    Run.eq d.message "`g` is not affine in `a`";
    Run.contains (List.hd d.fixes).title "lift `g` to a top-level fn and declare (affine a)";
    only "once/polymorphic" "(fn f ((c : conn)) : unit (letrec ((g (x) (tuple x x))) (match (g c) ((tuple a b) (do (close a) (close b))))))";
    let dup_alias = "(fn dup ((x : a)) : (tuple a a) (tuple x x))\n(fn f ((c : conn)) : unit (let ((d dup)) (match (d c) ((tuple a b) (do (close a) (close b))))))" in
    only "once/polymorphic" dup_alias;
    Run.eq ~show:lc (at (one "once/polymorphic" dup_alias)) (pos dup_alias "d c)");
    only "once/polymorphic" "(fn f ((c : conn)) : unit (let ((mkr (lambda (x) (ref x)))) (let ((r (mkr c))) (do (close (deref r)) (close (deref r))))))";
    only "once/polymorphic" "(fn f ((c : conn)) : unit (let ((one (lambda (x) [x]))) (match (one c) ((:: a _) (close a)) ([] ()))))";
    only "once/polymorphic" "(fn f ((x : a)) : (tuple a a) (affine a) (let ((d (lambda (y) (tuple y y)))) (d x)))";
    (* a local polymorphic lambda at a non-once type, and a monomorphic once lambda applied once *)
    ok "(fn f ((n : int)) : int (let ((g (lambda (x) (tuple x x)))) (match (g n) ((tuple a b) (+ a b)))))";
    ok "(fn f ((c : conn)) : unit (let ((g (lambda ((x : conn)) (close x)))) (g c)))");

  Run.register "once: shared once values" (fun () ->
    (* a sig val of a once type, through a functor *)
    let sig_once_val = "(sig S (type t once) (val v : t) (val use : (-> t unit)))\n(functor F ((X : S)) (fn f ((u : unit)) : unit (do (X.use X.v) (X.use X.v))))" in
    only "once/toplevel" sig_once_val;
    let d = one "once/toplevel" sig_once_val in
    Run.eq ~show:lc (at d) (pos sig_once_val "v : t)");
    Run.eq d.message "`v` has once type `t`; a shared value is unbounded uses \xe2\x80\x94 export a factory `(-> unit t)` instead";
    (* an .nli val of a once type, at the item in the .nli *)
    let nli = "(type conn opaque once)\n(val c0 : conn)\n(val close : (-> conn unit))\n" in
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "once/toplevel") (with_nli_diags nli "(fn f ((u : unit)) : unit (do (X.close X.c0) (X.close X.c0)))") with
    | [ d ] ->
        Run.eq (Filename.basename d.primary.span.file, d.primary.span.start.line) ("x.nli", 2);
        Run.contains d.message "`c0` has once type `conn`"
    | ds -> failwith (Printf.sprintf "%d once/toplevel" (List.length ds)));
    Run.eq ~show (with_nli "(type conn opaque once)\n(val mk : (-> unit conn))\n(val close : (-> conn unit))\n" "(fn f ((u : unit)) : unit (X.close (X.mk ())))") []);

  Run.register "once: specification terms" (fun () ->
    let assert_consume = "(fn f ((c : conn)) : unit (do (assert (= (close c) ())) (close c)))" in
    only "once/guard" assert_consume;
    let d = one "once/guard" assert_consume in
    Run.eq ~show:lc (at d) (pos assert_consume "c) ())");
    Run.eq d.message "a specification term may not consume `c`";
    only "once/guard" "(fn f ((c : conn)) : unit (ensures (= (close c) ())) (close c))";
    only "once/guard" "(fn f ((c : conn)) : unit (requires (= (close c) ())) (close c))";
    only "once/guard" "(fn f ((c : conn)) : unit (do (assume (= (close c) ())) (close c)))";
    ok "(fn f ((c : conn)) : unit (ensures (= (quota c) 1)) (close c))";
    (* reads after the consume are not uses *)
    ok "(fn f ((c : conn)) : unit (do (close c) (assert true)))");

  Run.register "once: arity of a complete call" (fun () ->
    ok "(fn mkh ((c : conn)) : (-> int unit) (do (close c) (lambda ((n : int)) (let ((_ n)) ()))))\n(fn f ((c : conn)) : unit ((mkh c) 1))";
    only "once/partial" "(fn send ((c : conn) (n : int)) : conn (let ((_ n)) c))\n(fn f ((c : conn)) : unit (let ((g (send c))) (close (g 1))))");

  Run.register "once: long names fit" (fun () ->
    let n = String.make 120 'c' in
    let src = Printf.sprintf "(fn charge ((x : int)) : (result conn err) (Ok (mk x)))\n(fn w ((x : int)) : (result unit err) (Ok ()))\n(fn f ((%s : conn) (b : bool)) : (result unit err) (let? ((_ (w 1))) (if b (Ok (close %s)) (Ok ()))))" n n in
    let ds = Testlib.diags (base ^ src) in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "once/dropped"; "once/dropped" ];
    List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 || not (String.ends_with ~suffix:"`_`" d.message) then failwith d.message) ds);

  Run.register "once: spans" (fun () ->
    let src = "(fn f ((c : conn)) : (-> unit unit) (lambda ((u : unit)) (close c)))" in
    let d = one "once/captured" src in
    Run.eq ~show:lc (at d) (pos src "c)))");
    Run.eq ~show:sites (secs d) [ pos ~nth:2 src "c : conn" ];
    let src = "(fn send ((c : conn) (n : int)) : conn (let ((_ n)) c))\n(fn f ((c : conn)) : unit (let ((g (send c))) (close (g 1))))" in
    Run.eq ~show:lc (at (one "once/partial" src)) (pos src "c))) (close");
    let src = "(fn esc ((c : conn)) : conn (borrow c) c)" in
    let d = one "once/borrow-escape" src in
    Run.eq ~show:lc (at d) (let l, c = pos src "(borrow c) c)" in (l, c + 11));
    Run.eq ~show:sites (secs d) [ pos ~nth:2 src "c : conn" ];
    let src = "(fn f ((x : (option int)) (c : conn)) : unit (match x ((Some y) (when (do (close c) true)) (close c)) (_ (close c))))" in
    Run.eq ~show:lc (at (one "once/guard" src)) (pos src "c) true");
    let src = "(fn f ((x : (option conn))) : unit (match x ((as (Some c) o) (close c)) (None ())))" in
    Run.eq ~show:lc (at (one "once/as-duplicate" src)) (pos src "(close c)) (None");
    let src = "(fn f ((c : conn)) : bool (Option.is_some (Some c)))" in
    Run.eq ~show:lc (at (one "once/polymorphic" src)) (pos src "Option.is_some"))

let init_partial () =
  Run.register "once: partial through a type variable result" (fun () ->
    let send = "(fn send ((c : conn) (n : int)) : unit (do (close c) (let ((_ n)) ())))\n" in
    let app_partial = send ^ "(fn app ((k : (-> a b)) (x : a)) : b (affine a) (k x))\n(fn f ((c : conn)) : unit (let ((g (app send c))) (do (g 1) (g 2))))" in
    only "once/partial" app_partial;
    let d = one "once/partial" app_partial in
    Run.eq ~show:lc (at d) (pos app_partial "c))) (do");
    Run.eq ~show:sites (secs d) [ pos ~nth:3 app_partial "c : conn" ];
    (* a written arrow result is a complete call *)
    ok "(fn mkh ((c : conn)) : (-> int unit) (do (close c) (lambda ((n : int)) (let ((_ n)) ()))))\n(fn f ((c : conn)) : unit ((mkh c) 1))";
    ok "(fn mkh ((~c : conn)) : (-> int unit) (do (close c) (lambda ((n : int)) (let ((_ n)) ()))))\n(fn f ((c : conn)) : unit ((mkh ~c:c) 1))";
    (* still refused *)
    only "once/partial" "(fn send ((~c : conn) (n : int)) : conn (let ((_ n)) c))\n(fn f ((c : conn)) : unit (let ((g (send ~c:c))) (do (close (g 1)) (close (g 2)))))";
    only "once/partial" "(fn mkh ((~c : conn) (~d : int)) : (-> int unit) (do (close c) (lambda ((n : int)) (let ((_ n)) ()))))\n(fn f ((c : conn)) : unit (let ((g (mkh ~c:c))) (do (g ~d:1 1) (g ~d:2 2))))";
    only "once/partial" "(fn mkh ((?o : int) (c : conn) (d : int)) : unit (do (close c) (let ((_ d)) ())))\n(fn f ((c : conn)) : unit (let ((g (mkh c))) (do (g 1) (g 2))))";
    only "once/partial" (send ^ "(fn f ((c : conn)) : unit (let ((k send)) (let ((g (k c))) (do (g 1) (g 2)))))"));

  Run.register "once: generalised let patterns" (fun () ->
    let tuple_pattern = "(fn f ((c : conn)) : unit (let (((tuple g h) (tuple (lambda (x) (tuple x x)) 1))) (match (g c) ((tuple a b) (do (close a) (close b))))))" in
    only "once/polymorphic" tuple_pattern;
    Run.eq ~show:lc (at (one "once/polymorphic" tuple_pattern)) (pos tuple_pattern "g c)");
    let as_pattern = "(fn f ((c : conn)) : unit (let (((as g g2) (lambda (x) (tuple x x)))) (match (g2 c) ((tuple p q) (do (close p) (close q))))))" in
    only "once/polymorphic" as_pattern;
    Run.eq ~show:lc (at (one "once/polymorphic" as_pattern)) (pos as_pattern "g2 c)");
    (* generalised, used at non-once types; and monomorphic once lambdas in a tuple *)
    ok "(fn f ((c : conn)) : unit (let (((tuple g h) (tuple (lambda (x) (tuple x x)) 1))) (let ((_ (g 1)) (_ (g true))) (close c))))";
    ok "(fn f ((c : conn) (d : conn)) : unit (let (((tuple g h) (tuple (lambda ((x : conn)) (close x)) (lambda ((y : conn)) (close y))))) (do (g c) (h d))))")

let init () =
  init_decl ();
  init_pass ();
  init_polymorphism ();
  init_partial ()

(* (phantom ..) on a shimmed .nli type *)
let () =
  let nli = "(type (conn s) opaque (shim \"Dbx.t\") (phantom s))\n(type open opaque)\n(type closed opaque)\n(val connect : (-> int (conn open)))\n(val close : (-> (conn open) (conn closed)))\n" in
  Run.register "once: phantom_distinct" (fun () ->
    Run.eq ~show [] (with_nli nli "(fn go ((n : int)) : (X.conn X.closed) (X.close (X.connect n)))");
    let uniq l = List.sort_uniq compare l in
    Run.eq ~show (uniq (with_nli nli "(fn bad ((c : (X.conn X.open))) : (X.conn X.closed) c)")) [ "type/mismatch" ];
    Run.eq ~show (uniq (with_nli nli "(fn bad ((c : (X.conn X.closed))) : (X.conn X.open) (X.close c))")) [ "type/mismatch" ]);
  Run.register "once: gadt_phantom_index_refused" (fun () ->
    Run.eq ~show (with_nli nli "(type (w a) (gadt (W () (w (X.conn X.open)))))") [ "type/gadt-phantom-index" ];
    (* a shim type without phantom parameters, and an nl type, are fine as indices *)
    Run.eq ~show (with_nli "(type q opaque (shim \"Queue.t\"))\n" "(type (w a) (gadt (W () (w X.q))))") [];
    Run.eq ~show (with_nli nli "(type (w a) (gadt (W () (w int))))\n(fn f ((c : (X.conn X.open))) : int 0)") []);
  Run.register "once: phantom attribute shape" (fun () ->
    Run.eq ~show (nli_codes "(type (conn s) opaque (shim \"A.t\") (phantom s))") [];
    Run.eq ~show (nli_codes "(type (conn s) opaque once (shim \"A.t\") (phantom s))") [];
    Run.eq ~show (nli_codes "(type (conn s) opaque (phantom s))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(type (conn s) opaque (shim \"A.t\") (phantom z))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(type (conn s) opaque (phantom s) (shim \"A.t\"))") [ "parse/bad-form" ];
    Run.eq ~show (nli_codes "(val f : int (phantom s))") [ "parse/bad-form" ])

let () =
  Run.register "once: phantom_index message is clipped" (fun () ->
    let long = String.make 120 'q' in
    let nli = Printf.sprintf "(type (%s s) opaque (shim \"A.t\") (phantom s))\n" long in
    let d = Testlib.temp_dir "nl-once" "" in
    Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
    let ds = snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") (Printf.sprintf "(import X (ocaml \"x.nli\"))\n(type (w a) (gadt (W () (w (X.%s int)))))" long)) in
    match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/gadt-phantom-index") ds with
    | d :: _ -> if String.length d.message > 160 then failwith d.message
    | [] -> failwith "no diagnostic")

(* Outcome.t is once-carrying, the prelude's affine marks *)
let () =
  Run.register "once: outcome and prelude affine marks" (fun () ->
    let c = Nl.Ty.TCon ({ modpath = []; name = "conn" }, []) in
    let env = Nl.Env.empty_module ~parent:None [] in
    Nl.Env.add_type env "conn" { tshim = None; tpath = { modpath = []; name = "conn" }; tparams = []; tdef = `Abstract; tphantom = []; tonce = true; ttarget = None };
    let outcome a e = Nl.Ty.TCon ({ modpath = [ "Outcome" ]; name = "t" }, [ a; e ]) in
    Run.eq (Nl.Env.once env (outcome c Nl.Ty.string_)) true;
    Run.eq (Nl.Env.once env (outcome Nl.Ty.int_ c)) true;
    Run.eq (Nl.Env.once env (outcome Nl.Ty.int_ Nl.Ty.string_)) false;
    ok "(fn f ((c : conn)) : (option unit) (Option.map close (Some c)))";
    ok "(fn f ((c : conn)) : (option unit) (Option.bind (Some c) (lambda ((x : conn)) (Some (close x)))))";
    ok "(fn f ((c : conn)) : unit (Option.fold () close (Some c)))";
    ok "(fn f ((r : (result conn err))) : (result unit err) (Result.bind r (lambda ((c : conn)) (Ok (close c)))))";
    ok "(fn f ((r : (result conn err))) : (result unit err) (Result.map close r))";
    ok "(fn f ((o : (Outcome.t conn err))) : (Outcome.t unit err) (Outcome.map close o))";
    ok "(fn f ((o : (Outcome.t conn err))) : (result unit (| (Refused err) (Unknown err))) (Outcome.to-result (Outcome.map close o)))";
    (* not affine: containers and comparators *)
    let has code src = Run.eq (List.mem code (errors (base ^ src))) true in
    has "once/in-container" "(fn f ((c : conn)) : (list unit) (List.map close [c]))";
    has "once/polymorphic" "(fn f ((a : (option conn)) (b : (option conn))) : bool (Option.equal (lambda ((x : conn) (y : conn)) true) a b))";
    has "once/in-container" "(fn f ((c : conn)) : (list conn) (Option.to_list (Some c)))")

(* the refused companions of the typestate examples. Each file of nl/tests/unit/once/examples/ is
   appended to the example it names and checked beside it (so the example's stub .nli imports resolve); the
   result reports exactly the listed code, an error except once/dropped. *)
let () =
  let companions =
    [ ("repair-reused.nl", "typestate-repair.nl", "once/reused");
      ("charge-letq.nl", "typestate-charge.nl", "once/dropped");
      ("pool-polymorphic.nl", "typestate-pool.nl", "once/polymorphic");
      ("pool-borrow-escape.nl", "typestate-pool.nl", "once/borrow-escape");
      ("pool-reused.nl", "typestate-pool.nl", "once/reused");
      ("response-reused.nl", "typestate-response.nl", "once/reused") ]
  in
  let examples = Filename.concat (Run.repo_root ()) "examples" in
  let diags_of file src = Nl.Diag.sort (snd (Testlib.run ~file:(Filename.concat examples file) src)) in
  Run.register "once: typestate refused companions" (fun () ->
    let dir = "nl/tests/unit/once/examples" in
    (* every file of the directory is in the table *)
    let files = Sys.readdir (Filename.concat (Run.repo_root ()) dir) |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".nl") in
    Run.eq ~show (List.sort compare files) (List.sort compare (List.map (fun (f, _, _) -> f) companions));
    List.iter
      (fun (f, ex, code) ->
        let src = Run.read (Filename.concat "examples" ex) ^ Run.read (Filename.concat dir f) in
        let ds = diags_of ("companion-" ^ f) src in
        Run.eq ~show (f :: List.map Nl.Diag.code ds) [ f; code ];
        Run.eq (f, List.for_all Nl.Diag.is_error ds) (f, code <> "once/dropped"))
      companions)

(* constructor-pattern binders typed by Infer; once types a
   functor application makes; the prelude's value defaults; a Maybe binder consumed after a join *)
let () =
  let codes_nli nli src = List.map Nl.Diag.code (with_nli_diags nli src) in
  Run.register "once: constructor binders from the typer" (fun () ->
    (* the prelude Outcome.t: a silent drop becomes once/dropped; a reuse stays once/reused *)
    let arms d = "((Outcome.Done " ^ d ^ ") ((Outcome.Refused _) ()) ((Outcome.Unknown _) ())" in
    only "once/dropped" ("(fn f ((o : (Outcome.t conn err))) : unit (match o " ^ arms "c) ()" ^ "))");
    only "once/reused" ("(fn f ((o : (Outcome.t conn err))) : unit (match o " ^ arms "c) (do (close c) (close c))" ^ "))");
    ok ("(fn f ((o : (Outcome.t conn err))) : unit (match o " ^ arms "c) (close c)" ^ "))");
    (* nested: Outcome.Done (Some h) *)
    only "once/dropped" ("(fn f ((o : (Outcome.t (option conn) err))) : unit (match o ((Outcome.Done (Some h)) ()) ((Outcome.Done None) ()) ((Outcome.Refused _) ()) ((Outcome.Unknown _) ())))");
    (* an .nli val returning Outcome.t, matched directly *)
    let pay = "(type (charge s) opaque once)\n(type pending opaque)\n(val create : (-> int (Outcome.t (charge pending) string)))\n(val confirm : (-> (charge pending) unit))\n" in
    let m body = "(fn f ((n : int)) : string (match (X.create n) ((Outcome.Done ch) " ^ body ^ ") ((Outcome.Refused e) e) ((Outcome.Unknown e) e)))" in
    Run.eq ~show (codes_nli pay (m "\"authorised\"")) [ "once/dropped" ];
    Run.eq ~show (codes_nli pay (m "(do (X.confirm ch) (X.confirm ch) \"twice\")")) [ "once/reused" ];
    Run.eq ~show (codes_nli pay (m "(do (X.confirm ch) \"ok\")")) [];
    (* a transparent .nli variant's payload *)
    let h = "(type (conn s) opaque once)\n(type out opaque)\n(type sent once (| (Placed (conn out)) (Gone int)))\n(val send : (-> unit sent))\n(val release : (-> (conn out) unit))\n" in
    let s body = "(fn f () : unit (match (X.send ()) ((X.Placed c) " ^ body ^ ") ((X.Gone _) ())))" in
    Run.eq ~show (codes_nli h (s "()")) [ "once/dropped" ];
    Run.eq ~show (codes_nli h (s "(do (X.release c) (X.release c))")) [ "once/reused" ];
    Run.eq ~show (codes_nli h (s "(X.release c)")) []);

  let fct = "(sig NUM (val n : int))\n(functor Mk ((X : NUM)) (sig (type t once) (val mk : (-> unit t)) (val use : (-> t unit)))\n  (type t once (| T))\n  (fn mk ((u : unit)) : t T)\n  (fn use ((x : t)) : unit (match x (T ()))))\n(module A (val n : int 1))\n(module C (Mk A))\n" in
  Run.register "once: functor application result is once" (fun () ->
    only "once/reused" (fct ^ "(fn f ((u : unit)) : unit (let ((x (C.mk ()))) (do (C.use x) (C.use x))))");
    only "once/dropped" (fct ^ "(fn g ((u : unit)) : unit (let ((x (C.mk ()))) ()))");
    ok (fct ^ "(fn g ((u : unit)) : unit (let ((x (C.mk ()))) (C.use x)))");
    (* the container refusal and the use-twice refusal agree *)
    only "once/in-container" (fct ^ "(fn f ((u : unit)) : (list C.t) [(C.mk ()) (C.mk ())])"));

  Run.register "once: value defaults are not affine" (fun () ->
    let src = "(fn f ((a : conn) (b : conn)) : conn (Option.value (Some a) b))" in
    only "once/polymorphic" src;
    let d = one "once/polymorphic" src in
    Run.eq d.message "`Option.value` is not affine in `a`";
    (match d.fixes with
    | [ fx ] -> Run.contains fx.Nl.Diag.title "match"
    | _ -> failwith "one fix");
    only "once/polymorphic" "(fn f ((r : (result conn err)) (b : conn)) : conn (Result.value r b))";
    (* Option.fold keeps (affine a); its b is not affine *)
    ok "(fn f ((c : conn)) : unit (Option.fold () close (Some c)))";
    only "once/polymorphic" "(fn f ((c : conn) (d : conn)) : conn (Option.fold d (lambda ((x : conn)) (do (close x) (mk 1))) (Some c)))");

  Run.register "once: a Maybe binder consumed after a join is only reused" (fun () ->
    only "once/reused" "(fn f ((b : bool) (c : conn)) : unit (do (if b (close c) ()) (close c)))";
    only "once/reused" "(fn f ((b : bool) (c : conn)) : unit (do (if b (close c) (let ((_ (quota c))) ())) (close c)))")

let () =
  Run.register "once: inline-record binder of a functor-parameter once type" (fun () ->
    let pre = "(fn zero ((u : unit)) : int 0)\n(sig S (type c once) (type w once (| (W (record (k : c) (n : int))) N)) (val mk : (-> unit w)) (val use : (-> c unit)))\n" in
    let f body = pre ^ "(functor F ((X : S)) (sig (val go : (-> unit unit)))\n  (fn go ((u : unit)) : unit (match (X.mk ()) ((X.W {k n}) " ^ body ^ ") (X.N ()))))" in
    only "once/dropped" (f "()");
    ok (f "(X.use k)");
    only "once/reused" (f "(do (X.use k) (X.use k))"))
