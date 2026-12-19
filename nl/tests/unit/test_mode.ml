(* Mode, capture analysis, group modes and moded types of expressions. *)
open Nl

let file src = Testlib.tast_file ~name:"test" src

let ctx_of src =
  let f = file src in
  (f, Mode.make (Grade.env f) f)

let show_mode = function Mty.Sendable -> "Sendable" | Mty.Local -> "Local"

(* every (scope, expr) of the file, in visiting order *)
let nodes ctx f =
  let acc = ref [] in
  Mode.iter ctx f (fun sc e -> acc := (sc, e) :: !acc);
  List.rev !acc

let find ctx f what pred =
  match List.find_opt (fun (_, (e : Tast.expr)) -> pred e) (nodes ctx f) with
  | Some x -> x
  | None -> failwith ("no node: " ^ what)

let is_var ?(path = []) ml (e : Tast.expr) =
  match e.e with Tast.Var v -> v.ml = ml && v.path = path | _ -> false

let is_app_of ml (e : Tast.expr) = match e.e with Tast.App (f, _) -> is_var ml f | _ -> false

let top_arrow = function Mty.Arrow (m, _, _) -> show_mode m | t -> "not an arrow: " ^ Mty.to_string t
let mty_mode ctx (sc, e) = top_arrow (Mode.mty ctx sc e)
let top ctx p = show_mode (Mode.top_mode ctx p).mode

(* captures without the sendable prelude operators ([+], [deref] ..): those with a binder or a local grade *)
let user cs = List.filter (fun (c : Mode.capture) -> not (c.binder = None && c.grade = Grade.Sendable)) cs

let init () =
  Run.register "mode: a three-link witness chain" (fun () ->
      let _, ctx =
        ctx_of
          "(val cache : (Hashtbl.t string int) (Hashtbl.create 16))\n\
           (fn h ((u : unit)) : int (Hashtbl.length cache))\n\
           (fn g ((u : unit)) : int (h u))\n\
           (fn f ((u : unit)) : int (g u))"
      in
      Run.eq ~show:Fun.id (top ctx [ "f" ]) "Local";
      Run.eq ~show:Fun.id (top ctx [ "h" ]) "Local";
      (match (Mode.top_mode ctx [ "f" ]).witness with
      | Some (Mode.Via [ "g" ]) -> ()
      | _ -> failwith "f: expected Via [g]");
      (match (Mode.top_mode ctx [ "h" ]).witness with
      | Some (Mode.Free ("cache", "(Hashtbl.t string int)")) -> ()
      | _ -> failwith "h: expected Free cache");
      let msg, sites = Mode.chain ctx [ "f" ] in
      Run.eq ~show:Fun.id msg "`f` is local: it mentions `g`, which mentions `h`, which mentions `cache : (Hashtbl.t string int)`";
      Run.eq ~show:string_of_int (List.length sites) 3);
  Run.register "mode: a recursive group with no local free variable is sendable" (fun () ->
      let _, ctx =
        ctx_of
          "(fn ev ((l : (list int))) : bool (match l ([] true) ((:: _ t) (od t))))\n\
           (fn od ((l : (list int))) : bool (match l ([] false) ((:: _ t) (ev t))))"
      in
      Run.eq ~show:Fun.id (top ctx [ "ev" ]) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "od" ]) "Sendable";
      Run.eq ~show:Fun.id (fst (Mode.chain ctx [ "ev" ])) "`ev` is sendable");
  Run.register "mode: a recursive group reaching a local value is local in every member" (fun () ->
      let _, ctx =
        ctx_of
          "(val r : (ref int) (ref 0))\n\
           (fn ev ((l : (list int))) : bool (match l ([] true) ((:: _ t) (od t))))\n\
           (fn od ((l : (list int))) : bool (match l ([] (= 0 (deref r))) ((:: _ t) (ev t))))"
      in
      Run.eq ~show:Fun.id (top ctx [ "ev" ]) "Local";
      Run.eq ~show:Fun.id (top ctx [ "od" ]) "Local";
      Run.eq ~show:Fun.id (fst (Mode.chain ctx [ "ev" ])) "`ev` is local: it mentions `od`, which mentions `r : (ref int)`");
  Run.register "mode: partial application" (fun () ->
      let f, ctx =
        ctx_of
          "(fn add-to ((t : (Hashtbl.t string int)) (k : string)) : unit (Hashtbl.replace t k 1))\n\
           (fn mk ((tbl : (Hashtbl.t string int))) : (-> string unit) (add-to tbl))\n\
           (fn add2 ((a : int) (b : int)) : int (+ a b))\n\
           (fn mk2 ((u : unit)) : (-> int int) (add2 1))"
      in
      Run.eq ~show:Fun.id (top ctx [ "add-to" ]) "Sendable";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "(add-to tbl)" (is_app_of "add-to"))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "(add2 1)" (is_app_of "add2"))) "Sendable";
      (* the remaining parameters: one string, unit result *)
      let sc, e = find ctx f "(add-to tbl)" (is_app_of "add-to") in
      Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx sc e)) "(-> string unit)";
      (* a user fn's Mty is n-ary, from its written parameters *)
      let sc, e = find ctx f "add2" (is_var "add2") in
      Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx sc e)) "(sendable (-> int int int))");
  Run.register "mode: let-bound closures carry their computed mode" (fun () ->
      let f, ctx =
        ctx_of
          "(fn f ((u : unit)) : unit\n\
          \  (let ((r (ref 0)) (bump (lambda ((u : unit)) (set! r (+ (deref r) 1))))) (bump ())))\n\
           (fn g ((u : unit)) : int\n\
          \  (let ((r 0) (bump2 (lambda ((u : unit)) (+ r 1)))) (bump2 ())))\n\
           (fn h ((u : unit)) : (-> unit unit)\n\
          \  (let ((r (ref 0)) (bump3 (lambda ((u : unit)) (set! r 1)))) (lambda ((v : unit)) (bump3 v))))"
      in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "bump" (is_var "bump"))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "bump2" (is_var "bump2"))) "Sendable";
      (* a closure mentioning bump3 captures it with a local grade *)
      let sc, lam = find ctx f "lambda over bump3" (fun e -> match e.e with Tast.Lambda ([ ("v", _) ], _) -> true | _ -> false) in
      (match user (Mode.captures ctx sc lam) with
      | [ { name = "bump3"; grade = Grade.Local (Grade.G_arrow, _); binder = Some _; _ } ] -> ()
      | cs -> failwith ("captures: " ^ String.concat ", " (List.map (fun (c : Mode.capture) -> c.name) cs)));
      Run.eq ~show:Fun.id (mty_mode ctx (sc, lam)) "Local";
      Run.eq ~show:Fun.id (top ctx [ "f" ]) "Sendable");
  Run.register "mode: shadowing is lexical" (fun () ->
      let f, ctx =
        ctx_of "(fn f ((pool : Par.pool)) : int (let ((x (ref 0))) (parallel pool (a (let ((x 1)) x)) (b 2) (+ a b))))"
      in
      let sc, e = find ctx f "parallel" (fun e -> match e.e with Tast.Parallel _ -> true | _ -> false) in
      match e.e with
      | Tast.Parallel { binds = [ (_, a); (_, b) ]; _ } ->
          Run.eq ~show:string_of_int (List.length (Mode.captures ctx sc a)) 0;
          Run.eq ~show:string_of_int (List.length (Mode.captures ctx sc b)) 0;
          (* the outer x, captured by a closure, is a different binder *)
          let f2, ctx2 = ctx_of "(fn f ((u : unit)) : (-> unit int) (let ((x (ref 0))) (lambda ((v : unit)) (let ((y x)) (let ((x 1)) x)))))" in
          let sc2, lam = find ctx2 f2 "lambda" (fun e -> match e.e with Tast.Lambda _ -> true | _ -> false) in
          (match user (Mode.captures ctx2 sc2 lam) with
          | [ { name = "x"; grade = Grade.Local (Grade.G_local, "(ref int)"); _ } ] -> ()
          | _ -> failwith "expected exactly the outer x")
      | _ -> failwith "parallel shape");
  Run.register "mode: unsafe_sendable" (fun () ->
      let f, ctx =
        ctx_of
          "(fn f ((u : unit)) : (-> unit int)\n\
          \  (let ((r (ref 0)) (y (unsafe_sendable r \"why\")) (z y))\n\
          \    (lambda ((v : unit)) (+ (deref y) (deref (unsafe_sendable r \"why\"))))))\n\
           (fn g ((u : unit)) : (-> unit int)\n\
          \  (let ((r (ref 0)) (y (unsafe_sendable r \"why\")) (z y)) (lambda ((v : unit)) (deref z))))"
      in
      let lams = List.filter (fun (_, (e : Tast.expr)) -> match e.e with Tast.Lambda _ -> true | _ -> false) (nodes ctx f) in
      match lams with
      | [ (s1, l1); (s2, l2) ] ->
          (match user (Mode.captures ctx s1 l1) with
          | [ { name = "y"; grade = Grade.Sendable; _ } ] -> ()
          | _ -> failwith "f: expected only y, sendable");
          Run.eq ~show:Fun.id (mty_mode ctx (s1, l1)) "Sendable";
          (match user (Mode.captures ctx s2 l2) with
          | [ { name = "z"; grade = Grade.Local _; _ } ] -> ()
          | _ -> failwith "g: expected z, local");
          Run.eq ~show:Fun.id (mty_mode ctx (s2, l2)) "Local"
      | _ -> failwith "two lambdas");
  Run.register "mode: parameters" (fun () ->
      let f, ctx = ctx_of "(fn f ((g : (-> int int)) (h : (sendable (-> int int)))) : int (+ (g 1) (h 2)))" in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "g" (is_var "g"))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "h" (is_var "h"))) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "f" ]) "Sendable";
      (* a lambda parameter's (sendable T) annotation grants nothing *)
      let f, ctx = ctx_of "(fn k ((u : unit)) : int ((lambda ((q : (sendable (-> int int)))) (q 1)) (lambda (x) x)))" in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "q" (is_var "q"))) "Local");
  Run.register "mode: letrec group" (fun () ->
      let f, ctx =
        ctx_of
          "(fn f ((n : (list int))) : int (letrec ((ev (k) (match k ([] 1) ((:: _ t) (od t)))) (od (k) (match k ([] 0) ((:: _ t) (ev t))))) (ev n)))\n\
           (fn g ((n : (list int))) : int\n\
          \  (let ((r (ref 0))) (letrec ((ev2 (k) (match k ([] (deref r)) ((:: _ t) (od2 t)))) (od2 (k) (match k ([] 0) ((:: _ t) (ev2 t))))) (od2 n))))"
      in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "ev" (is_var "ev"))) "Sendable";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "od2" (is_var "od2"))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "ev2" (is_var "ev2"))) "Local");
  Run.register "mode: Eio and ambient prelude items are local, others sendable" (fun () ->
      let f, ctx =
        ctx_of
          "(fn now ((c : Eio.clock)) : float (Eio.Time.now c))\n\
           (fn inc ((xs : (list int))) : (list int) (List.map (lambda (x) (+ x 1)) xs))"
      in
      let var path (e : Tast.expr) = match e.e with Tast.Var v -> v.path = path && v.nli <> None | _ -> false in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "Eio.Time.now" (var [ "Eio"; "Time" ]))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "List.map" (var [ "List" ]))) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "now" ]) "Local";
      Run.eq ~show:Fun.id (top ctx [ "inc" ]) "Sendable";
      Run.eq ~show:Fun.id (fst (Mode.chain ctx [ "now" ])) "`now` is local: it mentions `Eio.Time.now : (-> Eio.clock float)`");
  Run.register "mode: imported vals by audit" (fun () ->
      let nli = Filename.concat (Run.repo_root ()) "nl/tests/unit/send/audit.nli" in
      let f, ctx =
        ctx_of
          (Printf.sprintf
             "(import Ext (ocaml %S))\n(fn a ((x : int)) : int (Ext.safe x))\n(fn b ((x : int)) : int (Ext.raw x))" nli)
      in
      let var name (e : Tast.expr) = match e.e with Tast.Var v -> v.path = [ "Ext" ] && v.ml = "Ext." ^ name | _ -> false in
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "Ext.safe" (var "safe"))) "Sendable";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "Ext.raw" (var "raw"))) "Local";
      Run.eq ~show:Fun.id (top ctx [ "a" ]) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "b" ]) "Local");
  Run.register "mode: a sig val outside its module has its declared mode" (fun () ->
      let f, ctx =
        ctx_of
          "(module M (sig (val f : (-> int int)) (val f2 : (-> int int)))\n\
          \  (fn f ((x : int)) : int x)\n\
          \  (fn f2 ((x : int)) : int (f x)))\n\
           (fn g ((y : int)) : int (M.f y))"
      in
      let sc, e = find ctx f "M.f" (is_var ~path:[ "M" ] "f") in
      Run.eq ~show:Fun.id (mty_mode ctx (sc, e)) "Local";
      Run.eq ~show:Fun.id (top ctx [ "M"; "f" ]) "Sendable";
      (* inside M, the implementation's mode *)
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "f inside M" (is_var "f"))) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "M"; "f2" ]) "Sendable";
      Run.eq ~show:Fun.id (top ctx [ "g" ]) "Local");
  Run.register "mode: structural literals, joins and conflicts" (fun () ->
      let f, ctx =
        ctx_of
          "(fn add2 ((a : int) (b : int)) : int (+ a b))\n\
           (fn f ((b : bool) (r : (ref int))) : (-> int int)\n\
          \  (if b (lambda (x) x) (lambda (x) (+ x (deref r)))))\n\
           (fn g ((b : bool)) : (-> int int int)\n\
          \  (if b add2 (lambda (x) (lambda (y) (+ x y)))))\n\
           (fn h ((r : (ref int))) : (list (-> int int))\n\
          \  [ (lambda (x) x) (lambda (x) (+ x (deref r))) ])\n\
           (fn k ((u : unit)) : (tuple (-> int int) int) (tuple (lambda (x) x) 1))"
      in
      let is_if (e : Tast.expr) = match e.e with Tast.If _ -> true | _ -> false in
      let ifs = List.filter (fun (_, e) -> is_if e) (nodes ctx f) in
      (match ifs with
      | [ i1; i2 ] ->
          Run.eq ~show:Fun.id (mty_mode ctx i1) "Local";
          Run.eq ~show:string_of_int (List.length (Mode.conflicts ctx)) 0;
          ignore (Mode.mty ctx (fst i2) (snd i2));
          (match Mode.conflicts ctx with
          | [ (_, _, { kind = `Arity; _ }, _) ] -> ()
          | cs -> failwith (Printf.sprintf "expected one arity conflict, got %d" (List.length cs)))
      | _ -> failwith "two ifs");
      let sc, l = find ctx f "list" (fun e -> match e.e with Tast.List _ -> true | _ -> false) in
      Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx sc l)) "(list (-> int int))";
      let sc, t = find ctx f "tuple" (fun e -> match e.e with Tast.Tuple _ -> true | _ -> false) in
      Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx sc t)) "(tuple (sendable (-> int int)) int)")

(* Robustness: every expression of every example file gets an Mty and captures, and
   every top-level value a mode and a chain, without raising. *)
let init_walk () =
  Run.register "mode: every example expression has an Mty" (fun () ->
      List.iter
        (fun sub ->
          let dir = Filename.concat (Run.repo_root ()) sub in
          Sys.readdir dir |> Array.to_list
          |> List.filter (fun n -> Filename.check_suffix n ".nl")
          |> List.iter (fun n ->
                 let src = In_channel.with_open_bin (Filename.concat dir n) In_channel.input_all in
                 match Driver.check_source ~file:n src with
                 | Some f, _ ->
                     let ctx = Mode.make (Grade.env f) f in
                     Mode.iter ctx f (fun sc e ->
                         ignore (Mode.mty ctx sc e);
                         match e.e with Tast.Lambda _ -> ignore (Mode.captures ctx sc e) | _ -> ());
                     List.iter
                       (function
                         | Tast.TFn fs -> List.iter (fun (fn : Tast.fn) -> ignore (Mode.chain ctx [ fn.name ])) fs
                         | _ -> ())
                       f.tops
                 | None, _ -> ()))
        [ "examples" ])

let lambda_v (e : Tast.expr) = match e.e with Tast.Lambda ([ ("v", _) ], _) -> true | _ -> false

let init_joins () =
  Run.register "mode: two bindings of one variable are joined, not first-wins" (fun () ->
      let f, ctx =
        ctx_of
          "(fn pick ((x : a) (y : a)) : a y)\n\
           (fn f ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (s (lambda ((z : int)) z)) (h (pick s g)))\n\
          \    (lambda ((v : int)) (h v))))\n\
           (fn f2 ((u : unit)) : (-> int int)\n\
          \  (let ((s (lambda ((z : int)) z)) (s2 (lambda ((z : int)) (+ z 1))) (h2 (pick s s2))) h2))"
      in
      let apps = List.filter (fun (_, e) -> is_app_of "pick" e) (nodes ctx f) in
      (match apps with
      | [ a1; a2 ] ->
          Run.eq ~show:Fun.id (mty_mode ctx a1) "Local";
          Run.eq ~show:Fun.id (mty_mode ctx a2) "Sendable"
      | _ -> failwith "two picks");
      let sc, lam = find ctx f "lambda v" lambda_v in
      Run.eq ~show:Fun.id (mty_mode ctx (sc, lam)) "Local";
      match user (Mode.captures ctx sc lam) with
      | [ { name = "h"; grade = Grade.Local _; _ } ] -> ()
      | _ -> failwith "expected h, local");
  Run.register "mode: record literal fields and field access join their bindings" (fun () ->
      let f, ctx =
        ctx_of
          "(type (pr a) (record (p : a) (q : a)))\n\
           (fn f ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (s (lambda ((z : int)) z)) (w {p s q g}) (h (. w q)))\n\
          \    (lambda ((v : int)) (h v))))"
      in
      let sc, fld = find ctx f "(. w q)" (fun e -> match e.e with Tast.Field _ -> true | _ -> false) in
      Run.eq ~show:Fun.id (mty_mode ctx (sc, fld)) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "lambda v" lambda_v)) "Local");
  Run.register "mode: constructor payloads join their bindings" (fun () ->
      let f, ctx =
        ctx_of
          "(type (two a) (| (Two a a)))\n\
           (fn f ((u : unit)) : (two (-> int int))\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (s (lambda ((z : int)) z))) (Two s g)))\n\
           (fn f2 ((u : unit)) : (two (-> int int))\n\
          \  (let ((s (lambda ((z : int)) z))) (Two s s)))"
      in
      let ctors = List.filter (fun (_, (e : Tast.expr)) -> match e.e with Tast.Ctor { ml = "Two"; _ } -> true | _ -> false) (nodes ctx f) in
      match ctors with
      | [ (s1, c1); (s2, c2) ] ->
          Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx s1 c1)) "(two (-> int int))";
          Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx s2 c2)) "(two (sendable (-> int int)))"
      | _ -> failwith "two ctors");
  Run.register "mode: an assumed binder is assumed only in captures and partial-application arguments" (fun () ->
      let f, ctx =
        ctx_of
          "(fn ap ((k : (-> int int)) (n : int)) : int (k n))\n\
           (fn f ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (y (unsafe_sendable g \"ok\")) (h (do y)))\n\
          \    (lambda ((v : int)) (h v))))\n\
           (fn f2 ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (y (unsafe_sendable g \"ok\")) (z y))\n\
          \    (lambda ((v : int)) (z v))))\n\
           (fn f3 ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (y (unsafe_sendable g \"ok\")))\n\
          \    (lambda ((v : int)) (y v))))\n\
           (fn f4 ((u : unit)) : (-> int int)\n\
          \  (let ((r (ref 0)) (g (lambda ((z : int)) (+ z (deref r)))) (y (unsafe_sendable g \"ok\"))) (ap y)))"
      in
      let lams = List.filter (fun (_, e) -> lambda_v e) (nodes ctx f) in
      (match lams with
      | [ (s1, l1); (s2, l2); (s3, l3) ] ->
          (match user (Mode.captures ctx s1 l1) with
          | [ { name = "h"; grade = Grade.Local _; _ } ] -> ()
          | _ -> failwith "f: expected h, local");
          Run.eq ~show:Fun.id (mty_mode ctx (s1, l1)) "Local";
          (match user (Mode.captures ctx s2 l2) with
          | [ { name = "z"; grade = Grade.Local _; _ } ] -> ()
          | _ -> failwith "f2: expected z, local");
          Run.eq ~show:Fun.id (mty_mode ctx (s2, l2)) "Local";
          (match user (Mode.captures ctx s3 l3) with
          | [ { name = "y"; grade = Grade.Sendable; _ } ] -> ()
          | _ -> failwith "f3: expected y, sendable");
          Run.eq ~show:Fun.id (mty_mode ctx (s3, l3)) "Sendable"
      | _ -> failwith "three lambdas");
      (* mty of the bare y is the operand's ordinary Mty *)
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "y" (is_var "y"))) "Local";
      Run.eq ~show:Fun.id (mty_mode ctx (find ctx f "(ap y)" (is_app_of "ap"))) "Sendable");
  Run.register "mode: a polymorphic val's scheme variables are rigid in its body" (fun () ->
      let f, ctx = ctx_of "(val mk : (-> a (-> unit a)) (lambda (x) (lambda ((u : unit)) x)))" in
      let sc, lam = find ctx f "inner lambda" (fun e -> match e.e with Tast.Lambda ([ ("u", _) ], _) -> true | _ -> false) in
      match user (Mode.captures ctx sc lam) with
      | [ { name = "x"; grade = Grade.Local (Grade.G_var, _); _ } ] -> ()
      | _ -> failwith "expected x, G-Var local");
  Run.register "mode: a user name containing __1 is displayed as written" (fun () ->
      let f, ctx = ctx_of "(fn f ((x__1 : (ref int))) : (-> unit int) (lambda ((u : unit)) (deref x__1)))" in
      let sc, lam = find ctx f "lambda" (fun e -> match e.e with Tast.Lambda _ -> true | _ -> false) in
      match user (Mode.captures ctx sc lam) with
      | [ { name = "x__1"; _ } ] -> ()
      | cs -> failwith ("captures: " ^ String.concat ", " (List.map (fun (c : Mode.capture) -> c.name) cs)))

let init_macro_names () =
  Run.register "mode: a macro-marked local is displayed by its name" (fun () ->
      let f, ctx =
        ctx_of
          "(defmacro mkc :usage \"(mkc e)\" ((_ e) (let ((cell (ref e))) (lambda ((u : unit)) (deref cell)))))\n\
           (fn f ((u : unit)) : (-> unit int) (mkc 0))"
      in
      (* the template's binder is marked: Tast spells it cell__n *)
      ignore (find ctx f "cell__n" (fun e -> match e.e with Tast.Var { ml; _ } -> String.starts_with ~prefix:"cell__" ml | _ -> false));
      let sc, lam = find ctx f "lambda" (fun e -> match e.e with Tast.Lambda _ -> true | _ -> false) in
      match user (Mode.captures ctx sc lam) with
      | [ { name = "cell"; binder = Some _; _ } ] -> ()
      | cs -> failwith ("captures: " ^ String.concat ", " (List.map (fun (c : Mode.capture) -> c.name) cs)))

(* a type variable whose argument bindings have no join is a conflict. *)
let init_conflict () =
  Run.register "mode: arguments instantiating a variable with incompatible modes are a conflict" (fun () ->
      let f, ctx =
        ctx_of
          "(fn pick ((x : a) (y : a)) : a y)\n\
           (fn add2 ((a : int) (b : int)) : int (+ a b))\n\
           (fn f ((u : unit)) : (-> int int int) (pick add2 (lambda (x) (lambda (y) (+ x y)))))"
      in
      let sc, e = find ctx f "(pick add2 ..)" (is_app_of "pick") in
      Run.eq ~show:string_of_int (List.length (Mode.conflicts ctx)) 0;
      (* the variable falls back to the instance type: every arrow local *)
      Run.eq ~show:Fun.id (Mty.to_string (Mode.mty ctx sc e)) "(-> int (-> int int))";
      match Mode.conflicts ctx with
      | [ (_, p, { kind = `Arity; _ }, msg) ] ->
          Run.eq ~show:Fun.id msg "the arguments instantiate `a` with incompatible modes";
          if p <> e.path then failwith "the conflict is at the call"
      | cs -> failwith (Printf.sprintf "expected one arity conflict, got %d" (List.length cs)))
