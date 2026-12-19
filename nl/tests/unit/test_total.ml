(* Structural termination over fn groups. *)

let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let accept name src = Run.register ("total: accept " ^ name) (fun () -> strs (Testlib.total_codes src) [])
let reject name src = Run.register ("total: reject " ^ name) (fun () -> strs (Testlib.total_codes src) [ "total/no-decrease" ])

let reject_msg name src msg =
  Run.register ("total: reject " ^ name) (fun () ->
    strs (Testlib.total_codes src) [ "total/no-decrease" ];
    strs (Testlib.total_messages src) [ msg ])

let tree = "(type tree (| Leaf (Node tree int tree)))\n"
let rose = "(type rose (| (Rose int (list rose))))\n"
let rrose = "(type rrose (record (label : int) (kids : (list rrose))))\n"

let msgs = Testlib.total_messages

let init_mates_letrec () =
  let mate = "(fn loop ((n : int)) : int (partial \"event loop\") (step n))\n(fn step ((n : int)) : int (loop n))" in
  Run.register "total: partial mate exempts the cycle" (fun () -> strs (Testlib.total_codes mate) []);
  Run.register "total: a decreases member's unmeasured mate is total/no-decrease; measured mates leave the graph" (fun () ->
    let src = "(fn loop ((n : int)) : int (decreases n) (step n))\n(fn step ((n : int)) : int (loop n))" in
    strs (Testlib.total_codes src) [ "total/no-decrease" ];
    let src = "(fn loop ((n : int)) : int (decreases n) (step n))\n(fn step ((n : int)) : int (decreases n) (loop n))" in
    strs (Testlib.total_codes src) []);
  Run.register "total: partial mate's other members are still checked" (fun () ->
    let src = "(fn loop ((n : int)) : int (partial \"x\") n)\n(fn bad ((n : int)) : int (bad (+ n 1)))" in
    strs (Testlib.total_codes src) [ "total/no-decrease" ]);
  Run.register "total: letrec structural passes" (fun () ->
    strs (Testlib.total_codes "(fn f ((l : (list int))) : int (letrec ((go ((x : (list int))) (match x ([] 0) ((:: _ t) (+ 1 (go t)))))) (go l)))") []);
  Run.register "total: letrec non-structural rejected with lift hint" (fun () ->
    let src = "(fn f ((n : int)) : int (letrec ((go ((k : int)) (go (+ k 1)))) (go n)))" in
    strs (Testlib.total_codes src) [ "total/no-decrease" ];
    strs (msgs src) [ "recursive call to `go` does not decrease: argument 1 `…` is not a sub-term of a parameter" ];
    let d = List.hd (Testlib.total_diags src) in
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes)
      [ "lift it to a top-level fn to use (decreases e) or (partial \"reason\")" ])

(* ---------- iterator, converter and destructor tables; letrec outer relations ---------- *)

(* An accept must also typecheck, or the pass never ran and the empty list proves nothing. *)
let clean name src =
  Run.register ("total: " ^ name) (fun () ->
    strs (Testlib.total_codes src) [];
    strs (List.filter_map (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ ": " ^ d.message) else None) (Testlib.diags src)) [])

let ptree = "(type (tree a) (| (Node a (list (tree a)))))\n"
let all_derivers = "(derive show eq compare hash yojson sexp)"

let init_relations () =
  clean "iterator lambda element is smaller"
    (rose ^ "(fn size ((r : rose)) : int (match r ((Rose _ kids) (+ 1 (List.length (List.map (lambda ((c : rose)) (size c)) kids))))))");
  clean "iterator partial application"
    (rose ^ "(fn size ((r : rose)) : int (match r ((Rose _ kids) (+ 1 (List.length (List.map size kids))))))");
  clean "fold_left accumulator unknown (element accepted)"
    (rose ^ "(fn size ((r : rose)) : int (match r ((Rose _ kids) (List.fold_left (lambda ((acc : int) (c : rose)) (+ acc (size c))) 1 kids))))");
  Run.register "total: fold_left accumulator unknown" (fun () ->
    strs
      (Testlib.total_codes
         (rose
        ^ "(fn pick ((r : rose)) : rose (match r ((Rose _ kids) (List.fold_left (lambda ((acc : rose) (c : rose)) (pick acc)) r kids))))"))
      [ "total/no-decrease" ]);
  clean "Format.pp-list printer element"
    (ptree
   ^ "(fn pp-tree ((pp-a : (-> Format.formatter a unit)) (f : Format.formatter) (t : (tree a))) : unit\n\
     \  (match t ((Node x kids) (do (pp-a f x) (Format.pp-list (pp-tree pp-a) f kids)))))");
  clean "List.equal two elements"
    (ptree
   ^ "(fn equal-tree ((eq-a : (-> a a bool)) (p : (tree a)) (q : (tree a))) : bool\n\
     \  (match (tuple p q) ((tuple (Node x xs) (Node y ys)) (and (eq-a x y) (List.equal (equal-tree eq-a) xs ys)))))");
  Run.register "total: List.equal element positions are not swapped" (fun () ->
    (* second-to-last <- coll 1, last <- coll 2: the shrinking list must reach the parameter that shrinks *)
    strs
      (Testlib.total_codes
         (ptree
        ^ "(fn le ((eq-a : (-> a a bool)) (p : (tree a)) (q : (list (tree a)))) : bool\n\
          \  (match p ((Node x xs) (List.equal (lambda ((u : (tree a)) (v : (tree a))) (le eq-a v q)) xs q))))"))
      [ "total/no-decrease" ]);
  clean "converter Array.to_list"
    "(type at (| (A int (array at))))\n\
     (fn sz ((t : at)) : int (match t ((A n kids) (List.fold_left (lambda ((s : int) (c : at)) (+ s (sz c))) n (Array.to_list kids)))))";
  clean "destructor Yojson.Safe.view"
    "(fn depth ((j : Yojson.Safe.t)) : int (match (Yojson.Safe.view j) ((Yojson.Safe.List items) (+ 1 (depth-list items))) (_ 0)))\n\
     (fn depth-list ((xs : (list Yojson.Safe.t))) : int (match xs ([] 0) ((:: h t) (+ (depth h) (depth-list t)))))";
  reject "a view of an unrelated value is not smaller"
    "(fn depth ((j : Yojson.Safe.t)) : int (match (Yojson.Safe.view (Yojson.Safe.make Yojson.Safe.Null)) ((Yojson.Safe.List (:: h _)) (depth h)) (_ 0)))";
  clean "letrec outer relation meet"
    (ptree
   ^ "(fn tree-of-sexp ((a : (-> Sexp.t (result a string))) (j : Sexp.t)) : (result (tree a) string)\n\
     \  (match j\n\
     \    ((Sexp.List (:: x (:: (Sexp.List items) [])))\n\
     \     (let? ((v (a x))\n\
     \            (kids (letrec ((go (xs) (match xs ([] (Ok [])) ((:: h t) (let? ((y (tree-of-sexp a h)) (ys (go t))) (Ok (:: y ys)))))))\n\
     \                    (go items))))\n\
     \       (Ok (Node v kids))))\n\
     \    (_ (Error \"bad\"))))");
  clean "letrec outer relation meet with an Eq site"
    "(fn f ((l : (list int))) : int\n\
     \  (match l ([] 0) ((:: _ rest) (letrec ((go (xs) (match xs ([] 0) ((:: _ t) (+ (f t) (go t)))))) (+ (go rest) (go l))))))";
  reject "letrec outer relation meet of Lt and Eq is Eq"
    "(fn f ((l : (list int))) : int\n\
     \  (match l ([] 0) ((:: _ rest) (letrec ((go (xs) (f xs))) (+ (go rest) (go l))))))";
  reject "letrec outer relation meet with an unknown site"
    "(fn f ((l : (list int))) : int\n\
     \  (match l ([] 0) ((:: _ rest) (letrec ((go (xs) (match xs ([] 0) ((:: _ t) (+ (f t) (go t)))))) (+ (go rest) (go (:: 1 l)))))))";
  reject "letrec passed to an iterator over an unknown collection"
    "(fn f ((l : (list int))) : int\n\
     \  (match l ([] 0) ((:: _ rest) (letrec ((go (xs) (match xs ([] 0) ((:: _ t) (+ (f t) (go t)))))) (List.length (List.map go [rest]))))))";
  (* soundness: an internal call that grows the parameter voids the outer relation *)
  reject "letrec outer relation through a growing internal call"
    "(fn f ((l : (list int))) : int\n\
     \  (match l ([] 0) ((:: _ rest)\n\
     \    (letrec ((go (xs ks) (match ks ([] (f xs)) ((:: _ kt) (go (:: 1 (:: 1 xs)) kt))))) (go rest l)))))";
  (* derived code: every deriver over each recursive shape passes the structural check *)
  clean "derived recursive variant" ("(type tree (| Leaf (Node tree int tree)) " ^ all_derivers ^ ")");
  clean "derived parametric variant with a list field" ("(type (rose a) (| (Rose a (list (rose a)))) " ^ all_derivers ^ ")");
  clean "derived mutually recursive types"
    ("(type expr (| (Num int) (Neg expr) (Block (list stmt))) " ^ all_derivers ^ "\n  (and stmt (| (Eval expr) (Seq stmt stmt))))");
  clean "derived record with an array field"
    ("(type point (record (x : int) (y : int)) " ^ all_derivers ^ ")\n(type poly (record (pts : (array point))) " ^ all_derivers ^ ")");
  clean "derived recursive variant with an array field" ("(type at (| (A int (array at))) " ^ all_derivers ^ ")");
  clean "derived option field" ("(type (otree a) (| (ONode a (option (otree a)))) " ^ all_derivers ^ ")");
  clean "derived tuple field" ("(type (ttree a) (| (TLeaf a) (TNode (tuple int (ttree a)))) " ^ all_derivers ^ ")");
  (* record members reached through a field lookup, nested containers, result (gen cannot derive recursive
     records or mutual groups: expand/derive-unsupported, 08 §3) *)
  let all_gen = "(derive show eq compare hash yojson sexp gen)" in
  clean "derived recursive record with a list field" ("(type node (record (v : int) (kids : (list node))) " ^ all_derivers ^ ")");
  clean "derived recursive record with an option field" ("(type onode (record (v : int) (next : (option onode))) " ^ all_derivers ^ ")");
  clean "derived mutual variant and record"
    ("(type e (| (Lit int) (R r)) " ^ all_derivers ^ "\n  (and r (record (body : e)) " ^ all_derivers ^ "))");
  clean "derived nested list of lists" ("(type t (| L (N (list (list t)))) " ^ all_gen ^ ")");
  clean "derived array of options" ("(type t (| L (N (array (option t)))) " ^ all_gen ^ ")");
  clean "derived array of arrays" ("(type t (| L (N (array (array t)))) " ^ all_gen ^ ")");
  clean "derived result of the type" ("(type t (| L (N (result t t))) " ^ all_gen ^ ")");
  Run.register "total: every table entry names a prelude item" (fun () ->
    let missing = List.filter (fun (path, name) -> Nl.Total.prelude_item path name = None) (Nl.Total.table_names ()) in
    strs (List.map (fun (p, n) -> String.concat "." (p @ [ n ])) missing) []);
  Run.register "total: tables_doc renders every entry" (fun () ->
    let doc = Nl.Total.tables_doc () in
    let rows = List.length (List.filter (fun l -> String.length l > 0 && l.[0] = '|') (String.split_on_char '\n' doc)) in
    let entries = List.length Nl.Total.iterators + List.length Nl.Total.converters + List.length Nl.Total.destructors in
    (* one row per entry plus three header rows and three separator rows *)
    Run.eq ~show:string_of_int rows (entries + 6);
    let count q =
      let n = String.length q in
      let rec go i acc = if i + n > String.length doc then acc else go (i + 1) (if String.sub doc i n = q then acc + 1 else acc) in
      go 0 0
    in
    let want = Hashtbl.create 16 in
    let bump (p, n) = Hashtbl.replace want (p, n) (1 + Option.value ~default:0 (Hashtbl.find_opt want (p, n))) in
    List.iter (fun (p, n, _, _) -> bump (p, n)) Nl.Total.iterators;
    List.iter bump Nl.Total.converters;
    List.iter (fun (p, n, _) -> bump (p, n)) Nl.Total.destructors;
    Hashtbl.iter
      (fun (p, n) k ->
        let q = "| `" ^ String.concat "." (p @ [ n ]) ^ "`" in
        if count q <> k then failwith (Printf.sprintf "tables_doc has %d rows for %s, want %d" (count q) q k))
      want)

(* The tables are normative: spec 04 §2 must carry Total.tables_doc () verbatim (indented under
   rule 1), from its "Iterators (" line to the end of the destructor table. *)
let init_tables_spec () =
  Run.register "total: spec 04 §2 carries tables_doc verbatim" (fun () ->
    let path = Filename.concat (Run.repo_root ()) "spec/04-totality.md" in
    let lines = String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all) in
    let ind = "   " in
    let strip l = if String.starts_with ~prefix:ind l then String.sub l 3 (String.length l - 3) else l in
    let rec from = function
      | l :: rest when String.starts_with ~prefix:(ind ^ "Iterators (") l -> l :: rest
      | _ :: rest -> from rest
      | [] -> failwith "no Iterators table in spec/04-totality.md"
    in
    (* the destructor table is the third table: stop at the first non-table line after it *)
    let rec take tables in_table acc = function
      | l :: rest ->
          let row = String.starts_with ~prefix:(ind ^ "|") l in
          if (not row) && in_table && tables = 3 then List.rev acc
          else take (if row && not in_table then tables + 1 else tables) row (strip l :: acc) rest
      | [] -> List.rev acc
    in
    let got = String.concat "\n" (take 0 false [] (from lines)) ^ "\n" in
    Run.eq ~show:(fun s -> s) got (Nl.Total.tables_doc ()))

(* ---------- total/partial-in-logic (direct references only) ---------- *)

let pil name src msgs_expected =
  Run.register ("total: " ^ name) (fun () ->
    strs (Testlib.total_codes src) (List.map (fun _ -> "total/partial-in-logic") msgs_expected);
    strs (msgs src) msgs_expected)

let pf = "(fn pf ((n : int)) : int (partial \"x\") n)\n"

let init_logic_atoms () =
  pil "partial fn in requires is rejected" (pf ^ "(fn f ((n : int)) : int (requires (> (pf n) 0)) n)")
    [ "partial function `pf` used in requires" ];
  pil "partial fn in ensures is rejected" (pf ^ "(fn f ((n : int)) : int (ensures (> (pf result) 0)) n)")
    [ "partial function `pf` used in ensures" ];
  pil "partial fn in decreases is rejected" (pf ^ "(fn f ((n : int)) : int (decreases (pf n)) n)")
    [ "partial function `pf` used in decreases" ];
  pil "partial fn in its own requires is rejected" "(fn pf ((n : int)) : int (partial \"x\") (requires (> (pf n) 0)) n)"
    [ "partial function `pf` used in requires" ];
  pil "partial fn qualified in a module" "(module M (fn pf ((n : int)) : int (partial \"x\") n))\n(fn f ((n : int)) : int (requires (> (M.pf n) 0)) n)"
    [ "partial function `pf` used in requires" ];
  Run.register "total: partial-in-logic is reported at the atom" (fun () ->
    let d = List.hd (Testlib.total_diags (pf ^ "(fn f ((n : int)) : int (requires (> (pf n) 0)) n)")) in
    strs [ string_of_int d.primary.span.start.line; string_of_int d.primary.span.start.col; string_of_int d.primary.span.stop.col ]
      [ "2"; "39"; "41" ]);
  clean "total fn in requires is fine"
    "(fn tf ((n : int)) : int n)\n(fn f ((n : int)) : int (requires (> (tf n) 0)) n)";
  clean "an inner total fn shadows an outer partial one"
    (pf ^ "(module M (fn pf ((n : int)) : int n) (fn f ((n : int)) : int (requires (> (pf n) 0)) n))");
  pil "an inner partial fn shadows an outer total one"
    "(fn pf ((n : int)) : int n)\n(module M (fn pf ((n : int)) : int (partial \"x\") n) (fn f ((n : int)) : int (requires (> (pf n) 0)) n))"
    [ "partial function `pf` used in requires" ];
  clean "a predicate-local binder shadows a partial fn name"
    (pf ^ "(fn f ((n : int)) : int (requires (let ((pf 1)) (> pf 0))) n)");
  clean "a predicate lambda parameter shadows a partial fn name"
    (pf ^ "(fn f ((n : int)) : int (requires ((lambda ((pf : int)) (> pf 0)) n)) n)");
  clean "a parameter shadows a partial fn name" (pf ^ "(fn f ((pf : int)) : int (requires (> pf 0)) pf)");
  Run.register "total: letrec counterexample (fixpoint makes ys unknown)" (fun () ->
    strs
      (Testlib.total_codes
         "(fn f ((l1 : (list int)) (l2 : (list int))) : int (match l2 ([] 0) ((:: _ r2) (letrec ((go ((xs : (list int)) (ys : (list int))) (match xs ([] 0) ((:: _ t) (+ (f l1 ys) (go t xs)))))) (go l1 r2)))))")
      [ "total/no-decrease" ]);
  clean "three-deep nested letrec"
    "(fn f ((l : (list int))) : int (letrec ((a ((x : (list int))) (match x ([] 0) ((:: _ t) (+ 1 (letrec ((b ((y : (list int))) (match y ([] 0) ((:: _ u) (+ 1 (letrec ((c ((z : (list int))) (match z ([] 0) ((:: _ w) (+ 1 (c w)))))) (c u))))))) (b t))))))) (a l)))";
  Run.register "total: 12-deep letrec-in-letrec body checks in linear time" (fun () ->
    let d = 12 in
    let rec m k =
      if k > d then "0"
      else
        Printf.sprintf "(letrec ((go%d ((x%d : (list int))) (match x%d ([] 0) ((:: _ t%d) (+ 1 (go%d t%d)))))) (+ (go%d l) %s))" k k k k k k k (m (k + 1))
    in
    let src = Printf.sprintf "(fn f ((l : (list int))) : int %s)" (m 1) in
    let t0 = Unix.gettimeofday () in
    strs (Testlib.total_codes src) [];
    let dt = Unix.gettimeofday () -. t0 in
    if dt > 2.0 then failwith (Printf.sprintf "took %.1fs" dt));
  Run.register "total: nested letrec still rejects" (fun () ->
    strs
      (Testlib.total_codes
         "(fn f ((l : (list int))) : int (letrec ((a ((x : (list int))) (match x ([] 0) ((:: _ t) (letrec ((b ((y : (list int))) (match y ([] 0) ((:: _ u) (letrec ((c ((z : int)) (c (+ z 1)))) (c 0)))))) (b t)))))) (a l)))")
      [ "total/no-decrease" ])

(* ---------- the size-change closure is linear in the closure size ---------- *)

let timed name bound src want =
  Run.register ("total: " ^ name) (fun () ->
    let t0 = Unix.gettimeofday () in
    strs (Testlib.total_codes src) want;
    let dt = Unix.gettimeofday () -. t0 in
    if dt > bound then failwith (Printf.sprintf "took %.1f s, bound %.1f s" dt bound))

let init_perf () =
  let ps = List.init 8 (fun i -> Printf.sprintf "(p%d : (list int))" i) in
  (* two calls generate all 5 040 permutations of p1..p7: under the cap, so it must be accepted fast *)
  timed "8-parameter permuting fn checks fast" 5.0
    ("(fn f (" ^ String.concat " " ps ^ ") : int (match p0 ([] 0) ((:: _ t) (+ (f t p2 p1 p3 p4 p5 p6 p7) (f t p2 p3 p4 p5 p6 p7 p1)))))")
    [];
  (* a group of six: member k calls every member with (b c d e g a) rotated by k, truncated to five *)
  let rot k = let vs = [| "b"; "c"; "d"; "e"; "g"; "a" |] in String.concat " " (List.init 5 (fun i -> vs.((i + k) mod 6))) in
  let body = String.concat " " (List.init 6 (fun k -> Printf.sprintf "(f%d t %s)" k (rot k))) in
  let fn k =
    Printf.sprintf "(fn f%d ((a : (list int)) (b : (list int)) (c : (list int)) (d : (list int)) (e : (list int)) (g : (list int))) : int (match a ([] 0) ((:: _ t) (List.fold_left + 0 [%s]))))" k body
  in
  timed "6-member rotating group checks fast" 5.0 (String.concat "\n" (List.init 6 fn)) []

let init () =
  init_mates_letrec ();
  init_perf ();
  init_tables_spec ();
  init_relations ();
  init_logic_atoms ();
  reject "a recursive call inside a parallel branch is seen"
    "(fn f ((pool : Par.pool) (n : int)) : int (parallel pool (a (f pool n)) (b 1) (+ a b)))";
  reject "a parallel branch's argument is the outer binding, not an earlier branch's name"
    "(fn f ((pool : Par.pool) (xs : (list int))) : int (match xs ([] 0) ((:: _ t) (parallel pool (xs t) (b (f pool xs)) b))))";
  accept "a parallel branch's name is smaller in the body"
    "(fn f ((pool : Par.pool) (xs : (list int))) : int (match xs ([] 0) ((:: _ t) (parallel pool (ys t) (b 1) (+ b (f pool ys))))))";
  accept "length" "(fn length ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (length t)))))";
  accept "sum-tree"
    (tree ^ "(fn sum-tree ((t : tree)) : int (match t (Leaf 0) ((Node l v r) (+ (sum-tree l) (+ v (sum-tree r))))))");
  reject "mutual even?/odd? on integers"
    "(fn even? ((n : int)) : bool (if (= n 0) true (odd? (- n 1))))\n\
     (fn odd? ((n : int)) : bool (if (= n 0) false (even? (- n 1))))";
  accept "alternating lists"
    "(fn f ((xs : (list int)) (ys : (list int))) : int (match xs ([] 0) ((:: _ t) (g t ys))))\n\
     (fn g ((xs : (list int)) (ys : (list int))) : int (match ys ([] 0) ((:: _ t) (f xs t))))";
  accept "fold with a growing accumulator"
    "(fn go ((acc : (list int)) (l : (list int))) : (list int) (match l ([] acc) ((:: x t) (go (:: x acc) t))))";
  accept "record-of-list walk through a field match"
    (rrose
   ^ "(fn size ((r : rrose)) : int (match (. r kids) ([] 1) ((:: k t) (+ (size k) (forest t)))))\n\
      (fn forest ((rs : (list rrose))) : int (match rs ([] 0) ((:: r t) (+ (size r) (forest t)))))");
  accept "nested match two levels deep"
    "(fn pairs ((l : (list int))) : int (match l ([] 0) ((:: a t) (match t ([] a) ((:: b t2) (+ (* a b) (pairs t2)))))))";
  accept "as-pattern"
    "(fn f ((l : (list int))) : int (match l ([] 0) ((as (:: h t) whole) (+ h (+ (List.length whole) (f t))))))";
  reject "as-pattern alias is not smaller"
    "(fn f ((l : (list int))) : int (match l ([] 0) ((as (:: h t) whole) (+ h (f whole)))))";
  accept "or-pattern binding inside ctors"
    "(type e (| (A e) (B e) C))\n(fn depth ((x : e)) : int (match x ((or (A t) (B t)) (+ 1 (depth t))) (C 0)))";
  accept "immediately applied lambda"
    "(fn f ((l : (list int))) : int (match l ([] 0) ((:: _ tl) ((lambda ((p : int) (q : (list int))) (+ p (f q))) 1 tl))))";
  accept "tuple scrutinee"
    "(fn f ((a : (list int)) (b : (list int))) : int (match (tuple a b) ((tuple (:: _ ta) (:: _ tb)) (f ta tb)) (_ 0)))";
  accept "let alias" "(fn f ((l : (list int))) : int (match l ([] 0) ((:: _ t) (let ((t2 t)) (f t2)))))";
  accept "partial member is exempt" "(fn loop ((n : int)) : int (partial \"event loop\") (loop n))";
  reject_msg "argument swap" "(fn f ((a : int) (b : int)) : int (if (= a 0) b (f b a)))"
    "recursive call to `f` does not decrease: argument 1 `b` is parameter `b` (not smaller than `a`); argument 2 `a` is parameter `a` (not smaller than `b`)";
  reject_msg "shadowed parameter" "(fn f ((n : int)) : int (let ((n (- n 1))) (f n)))"
    "recursive call to `f` does not decrease: argument 1 `n` is not a sub-term of a parameter";
  reject_msg "growing integer" "(fn f ((n : int)) : int (if (> n 10) n (f (+ n 1))))"
    "recursive call to `f` does not decrease: argument 1 `…` is not a sub-term of a parameter";
  reject_msg "recursion through a ref"
    "(fn f ((n : int)) : int (let ((r (ref n))) (if (= n 0) 0 (f (deref r)))))"
    "recursive call to `f` does not decrease: argument 1 `…` is not a sub-term of a parameter";
  (* a filter over the children falls under the iterator rule: `c` is not a sub-term of a parameter *)
  reject_msg "a filter over the children"
    (rose ^ "(fn size ((r : rose)) : int (match r ((Rose _ kids) (+ 1 (List.length (List.of_seq (Seq.filter (lambda ((c : rose)) (> (size c) 0)) (List.to_seq kids))))))))")
    "recursive call to `size` does not decrease: argument 1 `c` is not a sub-term of a parameter";
  reject "call inside a lambda stored in a let"
    "(fn f ((l : (list int))) : int (match l ([] 0) ((:: _ t) (let ((g (lambda ((x : (list int))) (f x)))) (g t)))))";
  reject "member passed as a value" "(fn f ((l : (list int))) : int (match l ([] 0) ((:: _ t) (let ((g f)) (g t)))))";
  reject_msg "cycle without decrease"
    "(fn f ((n : int)) : int (if (= n 0) 0 (g n)))\n(fn g ((n : int)) : int (f n))"
    "recursive cycle `f → g → f` does not decrease; argument 1 `n` is parameter `n` (not smaller than `n`)";
  reject_msg "mutable field is not a sub-term"
    "(type node (record (v : int) (mutable next : (option node))))\n\
     (fn walk ((n : node)) : int (match (. n next) (None 0) ((Some m) (walk m))))"
    "recursive call to `walk` does not decrease: argument 1 `m` is not a sub-term of a parameter";
  reject_msg "recursion inside an assert"
    "(fn f ((n : int)) : int (do (assert (> (f n) 0)) n))"
    "recursive call to `f` does not decrease: argument 1 `n` is parameter `n` (not smaller than `n`)";
  reject_msg "recursion inside a requires predicate"
    "(fn f ((n : int)) : int (requires (> (f n) 0)) n)"
    "recursive call to `f` does not decrease: argument 1 `n` is parameter `n` (not smaller than `n`)";
  reject_msg "record pattern on a mutable field"
    "(type node (record (v : int) (mutable next : (option node))))\n\
     (fn walk ((n : node)) : int (match n ({v next} (match next (None v) ((Some m) (walk m))))))"
    "recursive call to `walk` does not decrease: argument 1 `m` is not a sub-term of a parameter";
  (* documented limit (04 §2): a rebuilt tuple is not a shape with a relation *)
  reject "rebuilt tuple argument"
    "(fn f ((p : (tuple (list int) int))) : int (match p ((tuple (:: _ t) k) (f (tuple t k))) (_ 0)))";
  Run.register "total: clauses and other calls are labelled secondaries" (fun () ->
    let labels src = List.map (fun ((s : Nl.Diag.span_info), l) -> (s.path, l)) (List.hd (Testlib.total_diags src)).secondary in
    let show l = String.concat "; " (List.map (fun (p, l) -> String.concat "." (List.map string_of_int p) ^ " " ^ l) l) in
    let swap = labels "(fn f ((a : int) (b : int)) : int (if (= a 0) b (f b a)))" in
    Run.eq ~show swap
      [ ([ 0; 5; 3; 1 ], "argument 1 `b` is parameter `b` (not smaller than `a`)");
        ([ 0; 5; 3; 2 ], "argument 2 `a` is parameter `a` (not smaller than `b`)") ];
    let cyc = labels "(fn f ((n : int)) : int (if (= n 0) 0 (g n)))\n(fn g ((n : int)) : int (f n))" in
    Run.eq ~show (List.map snd cyc |> List.map (fun l -> ([], l)))
      [ ([], "argument 1 `n` is parameter `n` (not smaller than `n`)"); ([], "argument 1 `n` is parameter `n` (not smaller than `n`)") ])

(* Req.view-json and Req.member? are destructors, so of-req-json decoders pass *)
let () =
  clean "of-req-json on a recursive type"
    "(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive of-req-json))\n\
     (type rose (| (Rose Req.text (list rose))) (derive of-req-json))\n\
     (type cell (record (v : int) (next : (option cell))) (derive of-req-json))";
  clean "destructor Req.view-json"
    "(fn depth ((j : Req.json)) : int (match (Req.view-json j) ((Req.List items) (+ 1 (depth-list items))) (_ 0)))\n\
     (fn depth-list ((xs : (list Req.json))) : int (match xs ([] 0) ((:: h t) (+ (depth h) (depth-list t)))))";
  clean "destructor Req.member?"
    "(fn find ((j : Req.json)) : int (match (Req.view-json j) ((Req.Assoc kvs) (match (Req.member? \"k\" kvs) ((Some v) (find v)) (None 0))) (_ 0)))"

(* a Req.json from a non-destructor source (a re-parse) is no sub-term *)
let () =
  reject "re-parsed Req.json"
    "(fn f ((j : Req.json)) : int (match (Req.json? (Req.json-to-text j)) ((Some k) (f k)) (None 0)))"
