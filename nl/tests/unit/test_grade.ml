(* Nl.Grade: type grades and grade signatures (07 §2). *)
open Nl
open Nl.Grade

let parse_ty s =
  match Core_parse.ty (List.hd (Reader.read_string ~file:"t" s).tops).form with
  | Ok t -> t
  | Error _ -> failwith ("parse_ty: " ^ s)

let p ?(m = []) name : Ty.path = { modpath = m; name }
let con ?m name args = Mty.Con (p ?m name, args)
let int_ = con "int" []

let show_grade = function
  | Sendable -> "Sendable"
  | Local (r, s) -> Printf.sprintf "Local (%s, %S)" (rule_name r) s

let show_tsig = function
  | Tlocal r -> "Tlocal " ^ rule_name r
  | Flows is -> "Flows [" ^ String.concat "; " (List.map string_of_int is) ^ "]"

let env_of src = env (Testlib.tast_file ~name:"test" src)
let empty = lazy (env_of "(val x : int 1)")
let g ?(inside = []) ?(rigid = []) e t = of_mty e ~inside ~rigid t
let is_rule r = function Local (r', _) -> r = r' | Sendable -> false

let init () =
  Run.register "grade: G-Base, G-Tuple, G-Refine" (fun () ->
      let e = Lazy.force empty in
      List.iter
        (fun n -> Run.eq ~show:show_grade (g e (con n [])) Sendable)
        [ "int"; "float"; "bool"; "char"; "string"; "unit" ];
      Run.eq ~show:show_grade (g e (Mty.Tuple [ int_; con "string" [] ])) Sendable;
      Run.eq ~show:show_grade (g e (Mty.Tuple [ int_; con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      Run.eq ~show:show_grade (g e (Mty.of_written (parse_ty "{x : int | (> x 0)}") Ty.int_)) Sendable);
  Run.register "grade: list, option, result flow; ref and array are G-Local" (fun () ->
      let e = Lazy.force empty in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "list")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "option")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "result")) (Flows [ 0; 1 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "ref")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "array")) (Tlocal G_local);
      Run.eq ~show:show_grade (g e (con "list" [ int_ ])) Sendable;
      Run.eq ~show:show_grade (g e (con "list" [ con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      Run.eq ~show:show_grade (g e (con "option" [ con "array" [ int_ ] ])) (Local (G_local, "(array int)"));
      Run.eq ~show:show_grade (g e (con "result" [ int_; con "string" [] ])) Sendable;
      Run.eq ~show:show_grade (g e (con "result" [ int_; con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      (* an error row: the join of its payloads *)
      Run.eq ~show:show_grade (g e (con "result" [ int_; con "$row" [ int_; con "string" [] ] ])) Sendable;
      Run.eq ~show:show_grade
        (g e (con "result" [ int_; con "$row" [ int_; con "ref" [ int_ ] ] ]))
        (Local (G_local, "(ref int)")));
  Run.register "grade: iarray flows; atomic, mutex and domain_local are sendable" (fun () ->
      let e = Lazy.force empty in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "iarray")) (Flows [ 0 ]);
      Run.eq ~show:show_grade (g e (con "iarray" [ int_ ])) Sendable;
      Run.eq ~show:show_grade (g e (con "iarray" [ con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      Run.eq ~show:show_grade (g e (con "atomic" [ int_ ])) Sendable;
      Run.eq ~show:show_grade (g e (con "domain_local" [ int_ ])) Sendable;
      Run.eq ~show:show_grade
        (g e (con "mutex" [ con ~m:[ "Hashtbl" ] "t" [ con "string" []; int_ ] ]))
        Sendable;
      Run.eq ~show:show_grade (g e (con "mutex" [ con "ref" [ int_ ] ])) Sendable);
  Run.register "grade: recursive and mutually recursive types at the coinductive fixpoint" (fun () ->
      let e = env_of "(type tree (| Leaf (Node tree int tree)))\n(type a1 (| (A a2)) (and a2 (| B (C a1 (ref int)))))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "tree")) (Flows []);
      Run.eq ~show:show_grade (g e (con "tree" [])) Sendable;
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "a1")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "a2")) (Tlocal G_local);
      Run.eq ~show:show_grade (g e (con "a1" [])) (Local (G_local, "a1"));
      Run.eq ~show:show_grade (g e (con "list" [ con "a2" [] ])) (Local (G_local, "a2")));
  Run.register "grade: a mutable field anywhere is G-Mut" (fun () ->
      let e = env_of "(type r (record (x : int) (mutable n : int)))\n(type w (| (W r)))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "r")) (Tlocal G_mut);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "w")) (Tlocal G_mut);
      if not (is_rule G_mut (g e (con "r" []))) then failwith "r: expected Local (G_mut, _)";
      if not (is_rule G_mut (g e (con "w" []))) then failwith "w: expected Local (G_mut, _)");
  Run.register "grade: (box a) flows" (fun () ->
      let e = env_of "(type (box a) (| (Box a)))\n(type (phantom a) (| P))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "box")) (Flows [ 0 ]);
      Run.eq ~show:show_grade (g e (con "box" [ int_ ])) Sendable;
      Run.eq ~show:show_grade (g e (con "box" [ con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "phantom")) (Flows []);
      Run.eq ~show:show_grade (g e (con "phantom" [ con "ref" [ int_ ] ])) Sendable);
  Run.register "grade: arrows by mode" (fun () ->
      let e = env_of "(type h (record (f : (sendable (-> int int)))))\n(type k (record (f2 : (-> int int))))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "h")) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "k")) (Tlocal G_arrow);
      Run.eq ~show:show_grade (g e (con "k" [])) (Local (G_arrow, "k"));
      Run.eq ~show:show_grade (g e (Mty.Arrow (Sendable, [ int_ ], int_))) Sendable;
      Run.eq ~show:show_grade (g e (Mty.Arrow (Local, [ int_ ], int_))) (Local (G_arrow, "(-> int int)")));
  Run.register "grade: free vs rigid type variables" (fun () ->
      let e = Lazy.force empty in
      Run.eq ~show:show_grade (g e ~rigid:[] (Mty.Var (7, false))) Sendable;
      Run.eq ~show:show_grade (g e ~rigid:[ 7 ] (Mty.Var (7, false))) (Local (G_var, "a"));
      Run.eq ~show:show_grade (g e ~rigid:[] (Mty.Var (7, true))) Sendable;
      Run.eq ~show:show_grade (g e ~rigid:[ 7 ] (Mty.Var (7, true))) Sendable;
      Run.eq ~show:show_grade (g e ~rigid:[ 7 ] (con "list" [ Mty.Var (7, false) ])) (Local (G_var, "a")));
  Run.register "grade: sig-declared grades inside and outside a module" (fun () ->
      let e = env_of "(module M (sig (type t)) (type t int))" in
      let mt = p ~m:[ "M" ] "t" in
      Run.eq ~show:show_tsig (tsig e ~inside:[ "M" ] mt) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] mt) (Tlocal G_sig);
      Run.eq ~show:show_grade (g e (con ~m:[ "M" ] "t" [])) (Local (G_sig, "M.t"));
      let e = env_of "(module M (sig (type t sendable)) (type t int))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] mt) (Flows []);
      let e = env_of "(module M (sig (type (box a) sendable)) (type (box a) (| (Box a))))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "M" ] "box")) (Flows [ 0 ]);
      (* a client type of M.t sees the declared grade *)
      let e = env_of "(module M (sig (type t)) (type t int))\n(type c (| (C M.t)))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p "c")) (Tlocal G_sig));
  Run.register "grade: prelude opaque types" (fun () ->
      let e = Lazy.force empty in
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Hashtbl" ] "t")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Buffer" ] "t")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Par" ] "pool")) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Par" ] "promise")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Yojson"; "Safe" ] "t")) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Yojson"; "Safe" ] "view")) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Sexp" ] "t")) (Flows []);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Eio" ] "env")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Nowhere" ] "t")) (Tlocal G_local);
      Run.eq ~show:show_grade (g e (con ~m:[ "Par" ] "pool" [])) Sendable;
      Run.eq ~show:show_grade (g e (con ~m:[ "Eio" ] "env" [])) (Local (G_local, "Eio.env")))
;;

let init_extra () =
  Run.register "grade: imported .nli types and functor applications" (fun () ->
      let nli = Testlib.temp_file "grade" ".nli" in
      Out_channel.with_open_bin nli (fun oc ->
          output_string oc
            "(type conn opaque)\n(type (cell a) opaque sendable (audit \"immutable\"))\n(type pair (| (P conn int)))\n");
      let e = env_of (Printf.sprintf "(import Db (ocaml %S))\n(val x : int 1)" nli) in
      Sys.remove nli;
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Db" ] "conn")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Db" ] "cell")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Db" ] "pair")) (Tlocal G_local);
      let e =
        env_of
          "(module A (type t int))\n(functor F ((X : (sig (type t)))) (sig (type u)) (type u (| (U X.t))))\n(module N (F A))"
      in
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:[ "F" ] "u")) (Tlocal G_sig);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "N" ] "u")) (Tlocal G_sig);
      Run.eq ~show:show_tsig (tsig e ~inside:[ "N" ] (p ~m:[ "N" ] "u")) (Flows []))

let init_functor_sigs () =
  Run.register "grade: a transparent parametric type in a functor parameter's sig" (fun () ->
      let e =
        env_of
          "(functor F ((X : (sig (type (box a) (| (Box a))) (type (cell a) (record (mutable v : a))))))\n  (val z : int 1))"
      in
      let pm = [ "$param"; "F"; "X" ] in
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:pm "box")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:pm "box")) (Flows [ 0 ]);
      Run.eq ~show:show_grade (g e ~inside:[ "F" ] (con ~m:pm "box" [ con "ref" [ int_ ] ])) (Local (G_local, "(ref int)"));
      Run.eq ~show:show_grade (g e ~inside:[ "F" ] (con ~m:pm "box" [ int_ ])) Sendable;
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:pm "cell")) (Tlocal G_mut);
      if not (is_rule G_mut (g e ~inside:[ "F" ] (con ~m:pm "cell" [ int_ ]))) then failwith "cell: expected G-Mut");
  Run.register "grade: a .nli type parameter named like a declared type is the parameter" (fun () ->
      let nli = Testlib.temp_file "grade" ".nli" in
      Out_channel.with_open_bin nli (fun oc ->
          output_string oc "(type conn opaque)\n(type (wrap conn) (| (W conn)))\n");
      let e = env_of (Printf.sprintf "(import Db (ocaml %S))\n(val x : int 1)" nli) in
      Sys.remove nli;
      Run.eq ~show:show_tsig (tsig e ~inside:[] (p ~m:[ "Db" ] "wrap")) (Flows [ 0 ]))

(* G-Data for GADTs (07 §2.2) *)
let door =
  "(type opened (| Opened)) (type closed (| Closed)) (type locked (| IsLocked))\n\
   (type (door s) (gadt (Open ((name : string)) (door opened)) (Shut ((name : string)) (door closed)) (Locked ((name : string) (code : int)) (door locked))))\n"

let init_gadt () =
  Run.register "grade: GADTs by G-Data" (fun () ->
      Run.eq ~show:show_tsig (tsig (env_of Test_gadt.expr_src) ~inside:[] (p "expr")) (Flows []);
      Run.eq ~show:show_tsig (tsig (env_of Test_gadt.vec_src) ~inside:[] (p "vec")) (Flows [ 1 ]);
      Run.eq ~show:show_tsig (tsig (env_of door) ~inside:[] (p "door")) (Flows []);
      Run.eq ~show:show_tsig
        (tsig (env_of "(type (box a) (gadt (Box ((r : (ref a))) (box a))))") ~inside:[] (p "box"))
        (Tlocal G_local);
      Run.eq ~show:show_tsig
        (tsig (env_of "(type (two a b) (gadt (T ((x : a)) (two a a))))") ~inside:[] (p "two"))
        (Flows [ 0; 1 ]));
  Run.register "grade: a GADT in a functor parameter's sig by G-Data" (fun () ->
      let e =
        env_of
          "(functor F ((X : (sig (type (vec n a) (gadt (Nil () (vec int a)) (Cons ((x : a) (xs : (vec n a))) (vec (list n) a)))) (type (cell a) (gadt (C ((r : (ref a))) (cell a)))))))\n  (val z : int 1))"
      in
      let pm = [ "$param"; "F"; "X" ] in
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:pm "vec")) (Flows [ 1 ]);
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:pm "cell")) (Tlocal G_local));
  Run.register "grade: locally abstract constants are G-Var" (fun () ->
      let e = Lazy.force empty in
      Run.eq ~show:show_grade (g e (Mty.plain (Ty.TCon (Ty.abstract "a", [])))) (Local (G_var, "a")))

let init_gadt_locals () =
  Run.register "grade: a GADT variable under a non-reflecting index is local" (fun () ->
      Run.eq ~show:show_tsig (tsig (env_of "(type (t a) (gadt (P ((x : a)) (t (mutex a)))))") ~inside:[] (p "t")) (Tlocal G_local);
      Run.eq ~show:show_tsig (tsig (env_of "(type (t a) (gadt (P ((x : a)) (t (atomic a)))))") ~inside:[] (p "t")) (Tlocal G_local);
      Run.eq ~show:show_tsig
        (tsig (env_of "(type (ph a) (| Ph))\n(type (t a) (gadt (P ((x : a)) (t (ph a)))))") ~inside:[] (p "t"))
        (Tlocal G_local);
      (* reflecting: a tuple, a list, a user type at a flowing parameter, in the GADT's group after it *)
      Run.eq ~show:show_tsig (tsig (env_of "(type (t a) (gadt (P ((x : a)) (t (tuple a int)))))") ~inside:[] (p "t")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig (tsig (env_of "(type (t a) (gadt (P ((x : a)) (t (list a)))))") ~inside:[] (p "t")) (Flows [ 0 ]);
      Run.eq ~show:show_tsig
        (tsig (env_of "(type (t a) (gadt (P ((x : a)) (t (wr a)))) (and (wr a) (| (W a))))") ~inside:[] (p "t"))
        (Flows [ 0 ]);
      (* a functor parameter's sig *)
      let e = env_of "(functor F ((X : (sig (type (t a) (gadt (A ((x : a)) (t (mutex a)))))))) (val z : int 1))" in
      Run.eq ~show:show_tsig (tsig e ~inside:[ "F" ] (p ~m:[ "$param"; "F"; "X" ] "t")) (Tlocal G_local))
