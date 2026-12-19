(* GADT declarations. Construction is ordinary HM. *)
open Testlib

let vec =
  "(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n"

let expr =
  "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n"

let show = String.concat ","
let expr_src = expr
let vec_src = vec

let one src =
  match diags src with
  | [ d ] -> d
  | ds -> failwith ("expected one diagnostic, got: " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds))

let hint_title (d : Nl.Diag.t) =
  match d.fixes with
  | [ { applicability = Hint; title; edits = []; _ } ] -> title
  | _ -> failwith "expected one hint fix"

let init () =
  Run.register "gadt decl: construction is ordinary HM" (fun () ->
    Run.eq ~show (codes (vec ^ "(val v : (vec (s z) int) (Cons 1 Nil))")) [];
    Run.eq ~show (codes (vec ^ "(val w : (vec z int) (Cons 1 Nil))")) [ "type/mismatch" ];
    Run.eq ~show (codes (expr ^ "(val e : (expr int) (Add (Int 1) (Bool true)))")) [ "type/mismatch" ]);
  Run.register "gadt decl: existential" (fun () ->
    let d = one "(type t (gadt (Pack ((x : a)) t)))" in
    Run.eq d.code "type/gadt-existential";
    Run.eq ~show:Fun.id d.message "constructor `Pack` of `t`: type variable `a` of an argument is not in its result type t";
    Run.eq ~show:Fun.id (hint_title d) "add `a` to the result type's indices, or give the argument a concrete type");
  Run.register "gadt decl: result head" (fun () ->
    let d = one "(type (expr a) (gadt (Int ((n : int)) (list int))))" in
    Run.eq d.code "type/gadt-result-head";
    Run.eq ~show:Fun.id d.message "constructor `Int` must build (expr _); its result type is (list int)";
    (match d.fixes with
    | [ { applicability = Machine; edits = [ Replace { path; replace; _ } ]; _ } ] ->
        Run.eq ~show:(fun p -> show (List.map string_of_int p)) path [ 0; 2; 1; 2; 0 ];
        Run.eq replace "expr"
    | _ -> failwith "expected one machine fix");
    let d = one "(type (expr a) (gadt (Int ((n : int)) (expr int bool))))" in
    Run.eq d.code "type/gadt-result-head";
    Run.eq ~show:Fun.id d.message "(expr int bool) has 2 indices; `expr` takes 1";
    Run.eq ~show:Fun.id (hint_title d) "give `expr` exactly 1 index");
  Run.register "gadt decl: refined index" (fun () ->
    let d = one "(type z (| Z)) (type (vec n a) (gadt (Nil () (vec {k : int | (= k 0)} a))))" in
    Run.eq d.code "type/gadt-refined-index";
    Run.eq ~show:Fun.id d.message "refinement in an index of GADT `vec`: {k : int | (= k 0)}";
    Run.eq ~show:Fun.id (hint_title d) "refine a constructor argument or a function parameter instead";
    Run.eq ~show (codes (expr ^ "(fn f ((e : (expr {x : int | (> x 0)}))) : int 0)")) [ "type/gadt-refined-index" ]);
  Run.register "gadt decl: refined index inside the declaration group" (fun () ->
    List.iter
      (fun src ->
        let d = one src in
        Run.eq ~show:Fun.id d.code "type/gadt-refined-index")
      [ "(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec {k : int | (= k 0)} a))) (vec (s n) a))))";
        "(type (w a) (gadt (W ((v : (g {k : int | (= k 0)}))) (w a))) (and (g a) (gadt (G ((x : int)) (g int)))))";
        "(type (r a) (| (R (g {k : int | (= k 0)}))) (and (g a) (gadt (G ((x : int)) (g int)))))" ]);
  Run.register "gadt decl: refined index through an alias" (fun () ->
    let g = "(type (g a) (gadt (G ((x : int)) (g int)))) (type (al a) (g a)) " in
    let d = one (g ^ "(fn f ((x : (al {k : int | (> k 0)}))) : int 0)") in
    Run.eq ~show:Fun.id d.code "type/gadt-refined-index";
    Run.eq ~show:Fun.id d.message "refinement in an index of GADT `g`: {k : int | (> k 0)}";
    let d = one (g ^ "(type (al2 b) (tuple b (al b))) (fn f ((x : (al2 {k : int | (> k 0)}))) : int 0)") in
    Run.eq ~show:Fun.id d.code "type/gadt-refined-index";
    Run.eq ~show (codes (g ^ "(val v : (al int) (G 1))")) [];
    Run.eq ~show (codes (g ^ "(type (pr b) (tuple b b)) (fn f ((x : (pr {k : int | (> k 0)}))) : int 0)")) []);
  Run.register "gadt decl: one diagnostic per gctor, first in order" (fun () ->
    let d = one "(type (expr a) (gadt (Pack ((x : b)) (list int))))" in
    Run.eq d.code "type/gadt-result-head");
  Run.register "gadt decl: recursive, grouped and any-type indices" (fun () ->
    Run.eq ~show
      (codes
         "(type (expr a) (gadt (Lit ((n : int)) (expr int)) (Box ((t : tree)) (expr tree))) (and tree (| Leaf (Node (expr int)))))")
      [];
    Run.eq ~show (codes (vec ^ "(fn f ((v : (vec int int))) : int 0)")) []);
  Run.register "gadt decl: a forward use of a GADT constructor is reported like a variant's" (fun () ->
    let use = "(val x : int (match (Lit 1) ((Lit n) n))) " in
    let g = codes (use ^ "(type (e a) (gadt (Lit ((n : int)) (e int))))") in
    Run.eq ~show g (codes (use ^ "(type (e a) (| (Lit int)))"));
    Run.eq (g <> []) true);
  Run.register "gadt decl: comparability walks constructor arguments" (fun () ->
    Run.eq ~show (codes "(type t (gadt (F ((f : (-> int int))) t))) (fn g ((x : t)) : bool (= x x))") [ "type/not-comparable" ]);
  Run.register "gadt decl: constructor schemes have their own variables" (fun () ->
    let f = tast_file ~name:"vec" vec in
    match List.find_opt (fun (d : Nl.Tast.typedef) -> d.dpath.name = "vec") f.typedefs with
    | Some { ddef = `Gadt [ ("Nil", [ ("a", a) ], [], nil_r); ("Cons", [ ("n", n); ("a", a') ], [ x; xs ], cons_r) ]; _ } ->
        Run.eq (a <> a' && a <> n && n <> a') true;
        Run.eq ~show:Fun.id (Nl.Ty.to_string nil_r ^ " | " ^ Nl.Ty.to_string cons_r) "(vec z a) | (vec (s a) b)";
        Run.eq ~show:Fun.id (Nl.Ty.to_strings [ x; xs; cons_r ] |> show) "a,(vec b a),(vec (s b) a)"
    | _ -> failwith "vec typedef shape")
;
  (* locally abstract constants and scoped equations. *)
  let open Nl.Ty in
  let con p = TCon (p, []) in
  let mismatches f = match f () with exception Mismatch _ -> () | _ -> failwith "expected Mismatch" in
  Run.register "ty: constants never link" (fun () ->
    let a = abstract "a" in
    mismatches (fun () -> unify (con a) int_);
    let v = fresh_var 1 in
    unify v (con a);
    Run.eq (equal v (con a)) true);
  Run.register "ty: unify under an equation links the unexpanded side" (fun () ->
    let a = abstract "a" in
    let v = fresh_var 1 in
    with_equations [ (a, int_) ] (fun () ->
      unify (con a) int_;
      unify int_ (con a);
      unify v (con a);
      Run.eq (equal v int_) true);
    Run.eq (repr v = con a) true;
    Run.eq (equal v int_) false);
  Run.register "ty: equations end with their scope" (fun () ->
    let a = abstract "a" in
    with_equations [ (a, int_) ] (fun () -> Run.eq (List.length !equations) 1);
    Run.eq (!equations = []) true;
    mismatches (fun () -> unify (con a) int_);
    (match with_equations [ (a, int_) ] (fun () -> failwith "boom") with
    | exception Failure _ -> ()
    | () -> failwith "expected the body's exception");
    Run.eq (!equations = []) true;
    mismatches (fun () -> unify (con a) int_));
  Run.register "ty: expand follows chains" (fun () ->
    let a = abstract "a" and b = abstract "b" in
    with_equations [ (a, con b); (b, list_ int_) ] (fun () ->
      Run.eq (expand (con a) = list_ int_) true;
      Run.eq (expand int_ == int_) true;
      unify (con a) (list_ int_);
      unify (con a) (con b);
      Run.eq (equal (con a) (list_ int_)) true));
  Run.register "ty: occurs check sees through equations" (fun () ->
    let a = abstract "a" in
    let v = fresh_var 1 in
    with_equations [ (a, list_ v) ] (fun () ->
      match unify v (con a) with exception Occurs _ -> () | () -> failwith "expected Occurs"));
  Run.register "ty: constants print by name" (fun () ->
    Run.eq ~show:Fun.id (to_string (con (abstract "a"))) "a";
    let n = abstract ~arm:true "n" in
    Run.eq ~show:Fun.id (to_string (con n)) "n'";
    Run.eq (is_arm_local n, is_arm_local (abstract "a")) (true, false);
    Run.eq (is_abstract n, is_abstract (abstract "a"), is_abstract { modpath = []; name = "a" }) (true, true, false);
    mismatches (fun () -> unify (con (abstract "a")) (con (abstract "a"))));
  Run.register "logic: constant sorts cannot collide with a user type" (fun () ->
    let t = TCon (abstract "t", []) in
    Run.eq (Nl.Logic.ty_name t <> Nl.Logic.ty_name (TCon ({ modpath = []; name = "t" }, []))) true;
    Run.eq (String.length (Nl.Logic.ty_name t) > 4 && String.sub (Nl.Logic.ty_name t) 0 4 = "$abs") true)
;
  (* refinement, skolemisation, escape and known types. *)
  let module G = Nl.Gadt in
  let path name = { modpath = []; name } in
  let tc name args = TCon (path name, args) in
  let expr t = tc "expr" [ t ] and vec n a = tc "vec" [ n; a ] and s n = tc "s" [ n ] and z = tc "z" [] in
  let m_t = path "m_t" in
  let known p = p.modpath = [] && p.name <> "m_t" in
  let cell () = ref (Unbound (fresh_id (), 1)) in
  let show_eqs eqs = "[" ^ String.concat "; " (List.map (fun (p, t) -> path_to_string p ^ " = " ^ to_string t) eqs) ^ "]" in
  let show_outcome = function
    | G.Refined eqs -> "Refined " ^ show_eqs eqs
    | Impossible (a, b) -> "Impossible (" ^ to_string a ^ ", " ^ to_string b ^ ")"
    | Not_abstract (`Flexible t) -> "Flexible " ^ to_string t
    | Not_abstract (`Abstract_type p) -> "Abstract_type " ^ path_to_string p
    | Not_abstract `Unknown_scrutinee -> "Unknown_scrutinee"
  in
  let refine ?(unknown = false) ?(eqs = []) ?(fresh = []) scrut result = G.refine ~unknown ~known ~eqs ~fresh ~scrut ~result in
  let is_impossible a b = function
    | G.Impossible (x, y) -> equal x a && equal y b
    | _ -> false
  in
  Run.register "gadt refine: an equation on a locally abstract index" (fun () ->
    let a = abstract "a" in
    match refine (expr (con a)) (expr int_) with
    | Refined [ (p, t) ] -> Run.eq (p = a && equal t int_) true
    | o -> failwith (show_outcome o));
  Run.register "gadt refine: a result cell links" (fun () ->
    let a = abstract "a" and c = cell () in
    (match refine ~fresh:[ c ] (expr (con a)) (expr (TVar c)) with
    | Refined [] -> ()
    | o -> failwith (show_outcome o));
    Run.eq (equal (TVar c) (con a)) true);
  Run.register "gadt refine: constructor clash" (fun () ->
    let o = refine (expr int_) (expr bool_) in
    Run.eq ~show:show_outcome (if is_impossible int_ bool_ o then Impossible (int_, bool_) else o) (Impossible (int_, bool_)));
  Run.register "gadt refine: occurs is impossible" (fun () ->
    let a = abstract "a" in
    match refine (vec (con a) int_) (vec (s (con a)) int_) with
    | Impossible _ -> ()
    | o -> failwith (show_outcome o));
  Run.register "gadt refine: under existing equations" (fun () ->
    let a = abstract "a" in
    let o = refine ~eqs:[ (a, int_) ] (expr (con a)) (expr bool_) in
    if not (is_impossible int_ bool_ o) then failwith (show_outcome o));
  Run.register "gadt refine: flexible scrutinee variable" (fun () ->
    let v = cell () in
    (match refine (expr (TVar v)) (expr int_) with
    | Not_abstract (`Flexible t) -> Run.eq (t == TVar v || equal t (TVar v)) true
    | o -> failwith (show_outcome o));
    Run.eq (match !v with Unbound _ -> true | Link _ -> false) true;
    Run.eq ~show:show_outcome (refine ~unknown:true (expr (TVar v)) (expr int_)) (Not_abstract `Unknown_scrutinee);
    Run.eq (match !v with Unbound _ -> true | Link _ -> false) true;
    (* a flexible variable meeting a result cell is not an error: the cell links *)
    let c = cell () in
    Run.eq ~show:show_outcome (refine ~fresh:[ c ] (expr (TVar v)) (expr (TVar c))) (Refined []);
    Run.eq (match !v with Unbound _ -> true | Link _ -> false) true);
  Run.register "gadt refine: an abstract index type" (fun () ->
    Run.eq ~show:show_outcome (refine (expr (con m_t)) (expr int_)) (Not_abstract (`Abstract_type m_t));
    Run.eq ~show:show_outcome (refine (expr int_) (expr (con m_t))) (Not_abstract (`Abstract_type m_t)));
  Run.register "gadt refine: shape clash" (fun () ->
    let o = refine (expr (TArrow (Nolabel, int_, int_))) (expr (TTuple [ int_; int_ ])) in
    (match o with Impossible _ -> () | o -> failwith (show_outcome o));
    (match refine (expr (TTuple [ int_ ])) (expr (TTuple [ int_; int_ ])) with Impossible _ -> () | o -> failwith (show_outcome o));
    match refine (expr int_) (expr (TArrow (Nolabel, int_, int_))) with Impossible _ -> () | o -> failwith (show_outcome o));
  Run.register "gadt refine: tuple accumulation" (fun () ->
    let n = abstract "n" and a = abstract "a" and b = abstract "b" in
    let scrut = TTuple [ vec (con n) (con a); vec (con n) (con b) ] in
    let first, second = match scrut with TTuple [ x; y ] -> (x, y) | _ -> assert false in
    let c1 = cell () in
    let eqs =
      match refine ~fresh:[ c1 ] first (vec z (TVar c1)) with
      | Refined [ (p, t) ] when p = n && equal t z -> [ (p, t) ]
      | o -> failwith (show_outcome o)
    in
    let c2 = cell () in
    Run.eq ~show:show_outcome (refine ~eqs ~fresh:[ c2 ] second (vec z (TVar c2))) (Refined []);
    let m = cell () and c3 = cell () in
    (match refine ~eqs ~fresh:[ m; c3 ] second (vec (s (TVar m)) (TVar c3)) with
    | Impossible (x, TCon ({ name = "s"; _ }, [ _ ])) when equal x z -> ()
    | o -> failwith (show_outcome o));
    (* equations found earlier in one walk are in force for the rest of it *)
    let k = abstract "k" in
    (match refine (TTuple [ con k; con k ]) (TTuple [ int_; bool_ ]) with
    | Impossible (x, y) when equal x int_ && equal y bool_ -> ()
    | o -> failwith (show_outcome o));
    match refine (TTuple [ con k; con k ]) (TTuple [ int_; int_ ]) with
    | Refined [ (p, t) ] when p = k && equal t int_ -> ()
    | o -> failwith (show_outcome o));
  Run.register "gadt refine: no refinement through an unknown head" (fun () ->
    let a = abstract "a" and b = abstract "b" in
    let mf t = TCon ({ modpath = [ "M" ]; name = "f" }, [ t ]) and eq x y = tc "eq" [ x; y ] in
    let mfp = { modpath = [ "M" ]; name = "f" } in
    let c = cell () in
    Run.eq ~show:show_outcome (refine ~fresh:[ c ] (eq (mf (con a)) (mf (con b))) (eq (TVar c) (TVar c))) (Not_abstract (`Abstract_type mfp));
    Run.eq ~show:show_outcome (refine (expr (mf (con a))) (expr (mf int_))) (Not_abstract (`Abstract_type mfp));
    Run.eq ~show:show_outcome (refine (expr (mf int_)) (expr (mf int_))) (Refined []);
    Run.eq ~show:show_outcome (refine ~eqs:[ (a, int_) ] (expr (mf (con a))) (expr (mf int_))) (Refined []);
    (* same known head, different arity *)
    match refine (expr int_) (tc "expr" [ int_; int_ ]) with Impossible _ -> () | o -> failwith (show_outcome o));
  Run.register "gadt refine: no equation over a flexible variable" (fun () ->
    let a = abstract "a" in
    let eq x y = tc "eq" [ x; y ] in
    let v = cell () and c = cell () in
    (match refine ~fresh:[ c ] (eq (list_ (TVar v)) (con a)) (eq (TVar c) (TVar c)) with
    | Not_abstract (`Flexible t) -> Run.eq (equal t (TVar v)) true
    | o -> failwith (show_outcome o));
    Run.eq (match !v with Unbound _ -> true | Link _ -> false) true;
    let c = cell () in
    Run.eq ~show:show_outcome (refine ~unknown:true ~fresh:[ c ] (eq (list_ (TVar v)) (con a)) (eq (TVar c) (TVar c))) (Not_abstract `Unknown_scrutinee);
    (* a fresh cell in the image is fine: skolemisation names it *)
    let c = cell () in
    match refine ~fresh:[ c ] (expr (con a)) (expr (list_ (TVar c))) with
    | Refined [ (p, _) ] when p = a -> ()
    | o -> failwith (show_outcome o));
  Run.register "gadt skolemize and escapes" (fun () ->
    let c = cell () and d = cell () in
    let d' = TVar d in
    d := Link int_;
    match G.skolemize [ (c, "n"); (d, "m") ] with
    | [ p ] ->
        Run.eq (is_arm_local p) true;
        Run.eq ~show:Fun.id p.name "n'";
        Run.eq (equal (TVar c) (con p)) true;
        Run.eq (equal d' int_) true;
        Run.eq (G.escapes [ p ] (vec (con p) int_) = Some p) true;
        Run.eq (G.escapes [ p ] int_ = None) true;
        Run.eq (G.escapes [ p ] (TArrow (Nolabel, int_, TTuple [ TVar c ])) = Some p) true
    | ps -> failwith (Printf.sprintf "expected one constant, got %d" (List.length ps)));
  Run.register "gadt known" (fun () ->
    let src = "(type t (| A)) (module M (sig (type u)) (type u int))" in
    let tops, ds = Nl.Core_parse.program (Nl.Reader.read_string ~file:"k.nl" src).tops in
    Run.eq ~show (List.map Nl.Diag.code ds) [];
    let ctx = Nl.Infer.make_ctx ~file:"k.nl" ~src ~module_name:"K" () in
    ignore (Nl.Infer_top.infer_tops ctx tops);
    Run.eq ~show (List.map Nl.Diag.code !(ctx.diags)) [];
    let k p = G.known ctx.env p in
    Run.eq (k (path "int"), k (path "list"), k (path "t")) (true, true, true);
    Run.eq (k { modpath = [ "M" ]; name = "u" }, k { modpath = [ "Hashtbl" ]; name = "t" }) (false, false);
    Run.eq (k (abstract "t"), k { modpath = [ "$param"; "F"; "X" ]; name = "t" }, k (path "nope")) (false, false, false))
;
  (* locally abstract fns and refining matches. *)
  let eval =
    "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n"
  in
  let no_type src = List.filter (fun c -> String.length c >= 5 && String.sub c 0 5 = "type/") (codes src) in
  let contains s sub =
    let n = String.length s and k = String.length sub in
    let rec go i = i + k <= n && (String.sub s i k = sub || go (i + 1)) in
    go 0
  in
  Run.register "gadt match: eval type-checks" (fun () -> Run.eq ~show (codes (expr_src ^ eval)) []);
  Run.register "gadt match: abstracts are recorded only for GADT-matching fns" (fun () ->
    let f = tast_file ~name:"abs" (expr_src ^ eval ^ "(fn id2 ((x : a)) : a x)\n") in
    let fns = List.concat_map (function Nl.Tast.TFn fs -> fs | _ -> []) f.tops in
    let find n = List.find (fun (g : Nl.Tast.fn) -> g.name = n) fns in
    let ev = find "eval" and id2 = find "id2" in
    (match ev.abstracts with
    | [ ("a", p) ] -> Run.eq (Nl.Ty.is_abstract p) true
    | _ -> failwith "eval: expected one abstract named a");
    Run.eq ~show:Fun.id (Nl.Ty.to_string (snd (List.hd ev.params))) "(expr a)";
    Run.eq (id2.abstracts = []) true;
    Run.eq (List.length id2.scheme.vars) 1);
  Run.register "gadt match: each arm returns at its own equation" (fun () ->
    Run.eq ~show
      (codes
         (expr_src
        ^ "(fn default ((e : (expr a))) : a (match e ((Int _) 0) ((Bool _) false) ((If _ t _) (default t)) ((Add _ _) 0) ((Eq _ _) true)))"
         ))
      []);
  Run.register "gadt match: polymorphic recursion through the scheme" (fun () ->
    Run.eq ~show
      (codes
         (expr_src
        ^ "(fn size ((e : (expr a))) : int (match e ((Int _) 1) ((Bool _) 1) ((If c t f) (+ (size c) (+ (size t) (size f)))) ((Add l r) (+ (size l) (size r))) ((Eq l r) (+ (size l) (size r)))))"
         ))
      []);
  Run.register "gadt match: body annotations name the abstract type" (fun () ->
    Run.eq ~show
      (codes (expr_src ^ eval ^ "(fn ev2 ((e : (expr a))) : a (let ((g (lambda ((x : (expr a))) (eval x)))) (g e)))"))
      []);
  Run.register "gadt match: unconstrained index cells are skolemised" (fun () ->
    let bad =
      vec_src ^ "(fn bad ((f : (-> a b)) (v : (vec n a))) : (vec n b) (match v (Nil Nil) ((Cons x _) (Cons (f x) Nil))))"
    in
    (match diags bad with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "type/mismatch";
        if not (contains d.message "n'" && contains d.message "z") then failwith ("message: " ^ d.message)
    | ds -> failwith ("expected one diagnostic, got: " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds)));
    Run.eq ~show
      (no_type
         (vec_src
        ^ "(fn map ((f : (-> a b)) (v : (vec n a))) : (vec n b) (match v (Nil Nil) ((Cons x xs) (Cons (f x) (map f xs)))))"
         ))
      []);
  Run.register "gadt match: nested constructor sub-patterns refine" (fun () ->
    Run.eq ~show (no_type (vec_src ^ "(fn second ((v : (vec (s (s n)) a))) : a (match v ((Cons _ (Cons y _)) y)))")) [];
    let expr_pair =
      "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))\n"
    in
    Run.eq ~show
      (no_type (expr_pair ^ "(fn left ((e : (expr (tuple int b)))) : int (match e ((Pair (Int n) _) n) (_ 0)))"))
      []);
  Run.register "gadt match: zip over two GADT parameters" (fun () ->
    Run.eq ~show
      (no_type
         (vec_src
        ^ "(fn zip ((u : (vec n a)) (v : (vec n b))) : (vec n (tuple a b)) (match (tuple u v) ((tuple Nil Nil) Nil) ((tuple (Cons x xs) (Cons y ys)) (Cons (tuple x y) (zip xs ys)))))"
         ))
      [])
;
  (* non-annotated contexts, impossible arms, let patterns. *)
  let all_diags src = List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) (diags src) in
  let one_of src =
    match diags src with
    | [ d ] -> d
    | _ -> failwith ("expected one diagnostic, got: " ^ show (all_diags src))
  in
  Run.register "gadt arms: a val matching on its own index" (fun () ->
    let src =
      expr_src
      ^ "(val ev : (-> (expr a) a) (lambda (e) (match e ((Int n) n) ((Bool b) b) ((If c t f) (unreachable)) ((Add l r) 0) ((Eq l r) false))))"
    in
    let d = one_of src in
    Run.eq ~show:Fun.id d.code "type/gadt-not-abstract";
    Run.eq ~show:Fun.id d.message "matching `Int` refines index `a` of (expr a), which is not locally abstract here";
    Run.eq ~show:Fun.id (hint_title d) "match in a top-level fn annotated with (expr a)";
    (* Exhaust is skipped for that match: an incomplete one gives the same single diagnostic *)
    let d =
      one_of (expr_src ^ "(val ev : (-> (expr a) a) (lambda (e) (match e ((Int n) n) ((Bool b) b))))")
    in
    Run.eq ~show:Fun.id d.code "type/gadt-not-abstract");
  Run.register "gadt arms: unknown scrutinee" (fun () ->
    let d =
      one_of
        (expr_src
       ^ "(fn all ((es : (list (expr int)))) : (list int) (List.map (lambda (e) (match e ((Int n) n) (_ 0))) es))")
    in
    Run.eq ~show:Fun.id d.code "type/gadt-not-abstract";
    Run.eq ~show:Fun.id d.message "the scrutinee's type is unknown where GADT constructor `Int` is matched; annotate it";
    Run.eq ~show:Fun.id (hint_title d) "annotate the parameter (e : (expr a))");
  Run.register "gadt arms: a letrec helper matching its own index" (fun () ->
    Run.eq ~show
      (codes
         (expr_src
        ^ "(val g : int (letrec ((h ((e : (expr a))) (match e ((Int n) n) (_ 0)))) (h (Int 1))))"))
      [ "type/gadt-not-abstract" ]);
  Run.register "gadt arms: an impossible arm" (fun () ->
    let f body =
      expr_src
      ^ Printf.sprintf
          "(fn f ((e : (expr int))) : int (match e ((Int n) n) ((Bool _) %s) ((If c t u) (f t)) ((Add l r) (+ (f l) (f r)))))"
          body
    in
    List.iter
      (fun body ->
        let d = one_of (f body) in
        Run.eq ~show:Fun.id d.code "total/redundant-arm";
        Run.eq ~show:Fun.id d.message "arm 2 is impossible: `Bool` builds (expr bool), not (expr int)";
        match d.fixes with
        | [ { title = "delete the arm"; applicability = Machine; edits = [ Delete { path; _ } ]; _ } ] ->
            Run.eq ~show:(fun p -> show (List.map string_of_int p)) path d.primary.path
        | _ -> failwith "expected one machine fix deleting the arm")
      [ "0"; "\"x\"" ]);
  Run.register "gadt arms: a concrete index needs no annotation" (fun () ->
    Run.eq ~show
      (codes (expr_src ^ "(test \"t\" (= (match (Int 1) ((Int n) n) ((Add _ _) 0) ((If _ _ _) 0)) 1))"))
      []);
  Run.register "gadt arms: let patterns never refine" (fun () ->
    Run.eq ~show
      (codes (expr_src ^ eval ^ "(fn f ((e : (expr a))) : int (let (((Int n) e)) n))"))
      [ "total/refutable-let" ]);
  Run.register "gadt arms: an or-pattern with one impossible alternative is not an impossible arm" (fun () ->
    let codes_of src = List.filter (fun c -> c = "total/redundant-arm") (codes src) in
    (* the impossible alternative is reported on its own (hint fix); the arm stays possible *)
    let d = one_of (expr_src ^ "(fn f ((e : (expr int))) : int (match e ((or (Int _) (Bool _)) 0) (_ 1)))") in
    Run.eq ~show:Fun.id d.message "alternative 2 of arm 1 is impossible: `Bool` builds (expr bool), not (expr int)";
    Run.eq ~show
      (codes_of (expr_src ^ "(fn f ((e : (expr int))) : int (match e ((or (Bool _) (Eq _ _)) 0) (_ 1)))"))
      [ "total/redundant-arm" ]);
  Run.register "gadt arms: same-named arm-local types print distinctly" (fun () ->
    let d =
      one_of
        (vec_src
       ^ "(fn same ((x : (vec n a)) (y : (vec n a))) : int 0)\n(fn f ((u : (vec n a)) (v : (vec m a))) : int (match (tuple u v) ((tuple (Cons _ xs) (Cons _ ys)) (same xs ys)) (_ 0)))"
        )
    in
    Run.eq ~show:Fun.id d.code "type/mismatch";
    match (d.expected, d.actual) with
    | Some e, Some a when e <> a -> ()
    | _ -> failwith ("expected distinct names: " ^ d.message));
  Run.register "gadt arms: a caller instantiates eval at two types" (fun () ->
    Run.eq ~show
      (codes (expr_src ^ eval ^ "(fn both ((x : (expr int)) (y : (expr bool))) : bool (if (eval y) (= (eval x) 1) false))"))
      []);
  Run.register "gadt arms: equations do not leak out of a clause" (fun () ->
    Run.eq ~show
      (codes (expr_src ^ "(fn g ((e : (expr a))) : a (let ((r (match e ((Int n) n) (_ 0)))) r))"))
      [ "type/mismatch" ])
;
  (* escape, or-pattern equations, joins and expected-type pushes. *)
  let fmt_src =
    "(type (fmt a) (gadt (Lit ((s : string) (k : (fmt a))) (fmt a)) (IntF ((k : (fmt a))) (fmt (-> int a))) (End () (fmt string))))\n"
  in
  let one_msg src code msg =
    let d = one_of src in
    Run.eq ~show:Fun.id d.code code;
    Run.eq ~show:Fun.id d.message msg;
    d
  in
  Run.register "gadt scope: an arm-local type escaping through the match" (fun () ->
    ignore
      (one_msg
         (vec_src ^ "(fn f ((v : (vec n a))) : int (let ((t (match v ((Cons _ xs) xs) (Nil Nil)))) 0))")
         "type/escape" "this match's type would mention `n'`, which exists only inside the `Cons` arm"));
  Run.register "gadt scope: an arm-local type escaping through an enclosing local" (fun () ->
    ignore
      (one_msg
         (vec_src
        ^ "(fn f ((v : (vec n a))) : int (let ((r (ref []))) (do (match v ((Cons _ xs) (set! r [xs])) (Nil ())) 0)))")
         "type/escape" "`r`'s type would mention `n'`, which exists only inside the `Cons` arm"));
  Run.register "gadt scope: a row payload mentioning an abstract type" (fun () ->
    ignore
      (one_msg
         (expr_src
        ^ "(fn f ((e : (expr a))) : (result int (| (Bad (expr a)))) (match e ((Int n) (Ok n)) (_ (fail Bad e))))")
         "type/escape" "error tag `Bad`'s payload mentions `a`, a locally abstract type of `f`; row payloads are file-wide");
    (* the signature's row alone (Infer_top): reported once, at the return annotation *)
    let d =
      one_msg
        (expr_src
       ^ "(fn g ((e : (expr a))) : (result int (| (Bad a))) (match e ((Int n) (Ok n)) (_ (Error (Bad (unreachable))))))")
        "type/escape" "error tag `Bad`'s payload mentions `a`, a locally abstract type of `g`; row payloads are file-wide"
    in
    Run.eq ~show:(fun p -> show (List.map string_of_int p)) d.primary.path [ 1; 4 ]);
  Run.register "gadt scope: an escaping payload never becomes the tag's file-wide payload" (fun () ->
    Run.eq ~show
      (codes
         (expr_src
        ^ "(fn f ((e : (expr a))) : (result int (| (Bad (expr a)))) (match e ((Int n) (Ok n)) (_ (fail Bad e))))\n(fn h ((x : int)) : (result int (| (Bad int))) (fail Bad x))"))
      [ "type/escape" ];
    let arm f = Printf.sprintf "(fn %s ((v : (vec n a))) : int (match v ((Cons _ xs) (match (fail Bad xs) ((Ok k) k) (_ 0))) (Nil 0)))\n" f in
    Run.eq ~show (codes (vec_src ^ arm "f" ^ arm "g")) [ "type/escape"; "type/escape" ];
    (* both orders: the first non-escaping use fixes the payload and is enforced *)
    let f = "(fn f ((e : (expr a))) : (result int (| (Bad (expr a)))) (match e ((Int n) (Ok n)) (_ (fail Bad e))))\n" in
    let g = "(fn g ((x : int)) : (result int (| (Bad int))) (fail Bad x))\n" in
    let k = "(fn k ((s : string)) : (result int (| (Bad string))) (fail Bad s))\n" in
    let msgs src = List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) (diags src) in
    let esc = "type/escape error tag `Bad`'s payload mentions `a`, a locally abstract type of `f`; row payloads are file-wide" in
    let mis = "error/row-payload-mismatch error tag Bad carries string here but int at its first use" in
    Run.eq ~show (msgs (expr_src ^ g ^ f)) [ esc ];
    Run.eq ~show (msgs (expr_src ^ g ^ f ^ k)) [ esc; mis ];
    Run.eq ~show (msgs (expr_src ^ f ^ g ^ k)) [ esc; mis ]);
  Run.register "gadt scope: an arm-local payload is named with its arm" (fun () ->
    ignore
      (one_msg
         (vec_src ^ "(fn f ((v : (vec n a))) : int (match v ((Cons _ xs) (match (fail Bad xs) ((Ok k) k) (_ 0))) (Nil 0)))")
         "type/escape" "error tag `Bad`'s payload mentions `n'`, which exists only inside the `Cons` arm; row payloads are file-wide");
    (* the match's type escapes through the same payload: reported once *)
    Run.eq ~show
      (codes (vec_src ^ "(fn f ((v : (vec n a))) : int (let ((t (match v ((Cons _ xs) (fail Bad xs)) (Nil (Ok 0))))) 0))"))
      [ "type/escape" ]);
  Run.register "gadt scope: a not-abstract arm reports no escape" (fun () ->
    Run.eq ~show
      (codes
         (vec_src
        ^ "(fn f ((v : (vec n a))) : int (let ((r (ref []))) ((lambda (w) (match w ((Cons _ xs) (do (set! r [xs]) 0)) (Nil 0))) v)))"))
      [ "type/gadt-not-abstract" ]);
  Run.register "gadt scope: or-pattern equations are the intersection" (fun () ->
    Run.eq ~show
      (codes
         (expr_src
        ^ "(fn f ((e : (expr a))) : a (match e ((or (Int _) (Add _ _)) 0) ((Bool b) b) ((If _ t _) (f t)) ((Eq _ _) true)))"))
      [];
    Run.eq ~show
      (codes
         (expr_src
        ^ "(fn f ((e : (expr a))) : a (match e ((or (Int _) (Bool _)) 0) ((If _ t _) (f t)) ((Add _ _) 0) ((Eq _ _) true)))"))
      [ "type/mismatch" ];
    let d = one_of (expr_src ^ "(fn f ((e : (expr int))) : int (match e ((or (Int _) (Bool _)) 0) (_ 1)))") in
    Run.eq ~show:Fun.id d.code "total/redundant-arm";
    match d.fixes with
    | [ { applicability = Hint; _ } ] -> ()
    | _ -> failwith "expected one hint fix");
  Run.register "gadt scope: a disagreeing arm suggests annotating the match" (fun () ->
    let d = one_of (expr_src ^ "(fn j ((e : (expr a))) : int (let ((r (match e ((Int n) n) ((Bool b) b) (_ 0)))) 0))") in
    Run.eq ~show:Fun.id d.code "type/mismatch";
    match d.fixes with
    | [ { title; _ } ] when contains title "annotate the match" -> ()
    | _ -> failwith "expected the annotate-the-match hint");
  Run.register "gadt scope: the equation ends with its arm" (fun () ->
    let d = one_of (expr_src ^ "(fn leak ((e : (expr a)) (x : a)) : int (do (match e ((Int _) ()) (_ ())) x))") in
    Run.eq ~show:Fun.id d.code "type/mismatch";
    let m = d.message and pre = "expected int, found a" and suf = "(the equation a = int ends with its arm)" in
    let n = String.length m in
    if not (String.length m <= 160 && n >= String.length pre && String.sub m 0 (String.length pre) = pre
            && n >= String.length suf && String.sub m (n - String.length suf) (String.length suf) = suf)
    then failwith ("message: " ^ m));
  Run.register "gadt scope: the expected arrow is pushed into a lambda arm" (fun () ->
    let go body =
      fmt_src
      ^ Printf.sprintf
          "(fn go ((f : (fmt a)) (acc : string)) : a (match f ((IntF k) (lambda (n) (go k (^ acc %s)))) ((Lit s k) (go k (^ acc s))) (End acc)))"
          body
    in
    let d = one_of (go "n") in
    Run.eq ~show:Fun.id d.code "type/mismatch";
    Run.eq ~show:Fun.id d.message "expected string, found int";
    (* the n atom of (^ acc n): fn body 4, match clause 2 (first arm), body 1, lambda body 2, app arg 2 *)
    Run.eq ~show:(fun p -> show (List.map string_of_int p)) d.primary.path [ 1; 5; 2; 1; 2; 2; 2 ];
    Run.eq ~show (codes (go "(Int.to_string n)")) []);
  Run.register "gadt scope: equations under a nested lambda" (fun () ->
    Run.eq ~show
      (codes
         (expr_src ^ eval
        ^ "(fn thunk ((e : (expr a))) : (-> unit a) (lambda ((u : unit)) (match e ((Int n) n) ((Bool b) b) ((If c t f) (eval (If c t f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r))))))"))
      [])
;
  (* exhaustiveness with index refinement. *)
  let missing_of src =
    match List.filter (fun (d : Nl.Diag.t) -> d.code <> "total/todo") (diags src) with
    | [ d ] -> d
    | ds -> failwith ("expected one diagnostic, got: " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds))
  in
  let zip =
    "(fn zip ((u : (vec n a)) (v : (vec n b))) : (vec n (tuple a b)) (match (tuple u v) ((tuple Nil Nil) Nil) ((tuple (Cons x xs) (Cons y ys)) (Cons (tuple x y) (zip xs ys)))))\n"
  in
  Run.register "gadt exhaust: a concrete index needs only its constructors" (fun () ->
    Run.eq ~show
      (codes
         (expr_src ^ eval
        ^ "(fn eval-int ((e : (expr int))) : int (match e ((Int n) n) ((Add l r) (+ (eval-int l) (eval-int r))) ((If c t f) (if (eval c) (eval-int t) (eval-int f)))))"
         ))
      []);
  Run.register "gadt exhaust: one-arm matches on refined vectors" (fun () ->
    Run.eq ~show (codes (vec_src ^ "(fn head ((v : (vec (s n) a))) : a (match v ((Cons x _) x)))")) [];
    Run.eq ~show (codes (vec_src ^ "(fn nil-only ((v : (vec z a))) : int (match v (Nil 0)))")) []);
  Run.register "gadt exhaust: zip needs two arms" (fun () -> Run.eq ~show (codes (vec_src ^ zip)) []);
  Run.register "gadt exhaust: nested coverage" (fun () ->
    Run.eq ~show (codes (vec_src ^ "(fn two ((v : (vec (s (s n)) a))) : a (match v ((Cons x (Cons _ _)) x)))")) [];
    let d = missing_of (vec_src ^ "(fn two ((v : (vec (s n) a))) : a (match v ((Cons x (Cons _ _)) x)))") in
    Run.eq ~show:Fun.id d.code "total/nonexhaustive";
    Run.eq ~show d.missing [ "(Cons _ Nil)" ]);
  Run.register "gadt exhaust: an empty space under a wildcard is not redundant" (fun () ->
    Run.eq ~show (codes (vec_src ^ "(fn absurd ((v : (vec int a))) : int (match v (_ 0)))")) []);
  Run.register "gadt exhaust: missing cases on (expr a)" (fun () ->
    let d =
      missing_of
        (expr_src
       ^ "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f)))))")
    in
    Run.eq ~show:Fun.id d.code "total/nonexhaustive";
    Run.eq ~show:Fun.id d.message "match on (expr a) misses 2 cases";
    Run.eq ~show d.missing [ "(Add _ _)"; "(Eq _ _)" ];
    match d.fixes with
    | { applicability = Machine; _ } :: _ -> ()
    | _ -> failwith "expected a machine-applicable first fix");
  Run.register "gadt exhaust: the inserted arms are possible" (fun () ->
    let src = expr_src ^ "(fn f ((e : (expr int))) : int (match e ((Int n) n)))\n" in
    let d = missing_of src in
    Run.eq ~show:Fun.id d.code "total/nonexhaustive";
    (* the two missing cases possible at (expr int), in declaration order (Int Bool If Add Eq) *)
    Run.eq ~show d.missing [ "(If _ _ _)"; "(Add _ _)" ];
    let fix = match d.fixes with ({ applicability = Machine; _ } as f) :: _ -> f | _ -> failwith "expected a machine fix" in
    let r, _ = Nl.Driver.apply_fixes (Nl.Reader.read_string ~file:"test.nl" src) [ ("m", fix) ] in
    let fixed = Nl.Fmt.format r in
    let cs = List.map Nl.Diag.code (diags_all fixed) in
    if cs = [] || List.exists (fun c -> c <> "total/todo") cs then failwith ("re-check: " ^ show cs ^ "\n" ^ fixed))
;
  Run.register "gadt exhaust: a pending check keeps its arm's equations" (fun () ->
    (* the inner scrutinee's row is open while the arm is typed: its check runs after the arm has
       ended, under the equations (n = z) captured when it was built *)
    Run.eq ~show
      (codes
         (vec_src
        ^ "(fn f ((u : (vec n a)) (v : (vec n a))) : int (match u (Nil (match (tuple v (Error A)) ((tuple Nil (Ok _)) 0) ((tuple Nil (Error A)) 1))) ((Cons _ _) 0)))"
         ))
      []);
  (* abstract index types *)
  Run.register "gadt arms: an abstract index type cannot refine" (fun () ->
    let d =
      one (expr_src ^ "(module M (sig (type t)) (type t int))\n(fn f ((e : (expr M.t))) : int (match e ((Int n) n) (_ 0)))")
    in
    Run.eq ~show:Fun.id d.code "type/gadt-not-abstract";
    Run.eq ~show:Fun.id d.message "cannot refine index M.t of (expr M.t): M.t is abstract here";
    Run.eq ~show:Fun.id (hint_title d) "export the index type transparently");
  Run.register "gadt arms: an abstract scrutinee head is a type, not an index" (fun () ->
    let d =
      one (expr_src ^ "(functor F ((X : (sig (type (t a))))) (fn f ((e : (X.t a))) : int (match e ((Int n) n) (_ 0))))")
    in
    Run.eq ~show:Fun.id d.code "type/gadt-not-abstract";
    Run.eq ~show:Fun.id d.message "cannot refine type X.t of (X.t a): X.t is abstract here")
