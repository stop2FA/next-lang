(* Size-change termination core. *)
open Nl.Sct

let a ?(s = false) src dst = { src; dst; strict = s }
let g ?(sites = [1]) f t arcs = { from_fn = f; to_fn = t; arcs; sites }
let is_ok = function Ok () -> true | Error _ -> false

let init () =
  Run.register "sct: single strict self loop terminates" (fun () ->
    Run.eq (terminates ~max_graphs:100 [ g 0 0 [a ~s:true 0 0] ]) (Ok ()));
  Run.register "sct: equal self loop fails" (fun () ->
    match terminates ~max_graphs:100 [ g 0 0 [a 0 0] ] with
    | Error (`Culprit c) -> Run.eq c.sites [1]
    | _ -> failwith "expected culprit");
  Run.register "sct: swap never decreases" (fun () ->
    match terminates ~max_graphs:100 [ g 0 0 [a 0 1; a 1 0] ] with
    | Error (`Culprit _) -> ()
    | _ -> failwith "expected culprit");
  let alt = [ g ~sites:[1] 0 1 [a ~s:true 0 0; a 1 1]; g ~sites:[2] 1 0 [a 0 0; a ~s:true 1 1] ] in
  Run.register "sct: alternating positions across two functions" (fun () ->
    Run.eq (is_ok (terminates ~max_graphs:100 alt)) true);
  Run.register "sct: lexicographic within one function" (fun () ->
    Run.eq (is_ok (terminates ~max_graphs:100
      [ g ~sites:[1] 0 0 [a ~s:true 0 0]; g ~sites:[2] 0 0 [a 0 0; a ~s:true 1 1] ])) true);
  Run.register "sct: culprit keeps all contributing sites" (fun () ->
    match terminates ~max_graphs:100 [ g ~sites:[1] 0 0 [a 0 0]; g ~sites:[2] 0 0 [a 0 0] ] with
    | Error (`Culprit c) -> Run.eq c.sites [1; 2]
    | _ -> failwith "expected culprit");
  Run.register "sct: too complex" (fun () ->
    Run.eq (terminates ~max_graphs:1 alt = Error `Too_complex) true);
  Run.register "sct: three-cycle strict only in the composite terminates" (fun () ->
    Run.eq (is_ok (terminates ~max_graphs:100
      [ g ~sites:[1] 0 1 [a 0 0]; g ~sites:[2] 1 2 [a 0 0]; g ~sites:[3] 2 0 [a ~s:true 0 0] ])) true);
  Run.register "sct: strict swap terminates through its square" (fun () ->
    Run.eq (is_ok (terminates ~max_graphs:100 [ g 0 0 [a ~s:true 0 1; a 1 0] ])) true);
  Run.register "sct: equal loop beside a strict loop is the culprit alone" (fun () ->
    match terminates ~max_graphs:100 [ g ~sites:[1] 0 0 [a 0 0]; g ~sites:[2] 0 0 [a ~s:true 0 0] ] with
    | Error (`Culprit c) -> Run.eq c.sites [1]
    | _ -> failwith "expected culprit")
;
  (* structural recursion through GADT constructor arguments. *)
  let vec =
    "(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n"
  and expr =
    "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n"
  in
  let no_decrease src = List.filter (fun c -> c = "total/no-decrease") (Testlib.total_codes src) in
  let sh = String.concat "," in
  Run.register "sct: GADT matches are structural" (fun () ->
    Run.eq ~show:sh
      (no_decrease
         (expr
        ^ "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))"))
      [];
    Run.eq ~show:sh
      (no_decrease
         (expr
        ^ "(fn size ((e : (expr a))) : int (match e ((Int _) 1) ((Bool _) 1) ((If c t f) (+ (size c) (+ (size t) (size f)))) ((Add l r) (+ (size l) (size r))) ((Eq l r) (+ (size l) (size r)))))"))
      [];
    Run.eq ~show:sh
      (no_decrease
         (vec ^ "(fn map ((f : (-> a b)) (v : (vec n a))) : (vec n b) (match v (Nil Nil) ((Cons x xs) (Cons (f x) (map f xs)))))"))
      [];
    Run.eq ~show:sh
      (no_decrease
         (vec
        ^ "(fn zip ((u : (vec n a)) (v : (vec n b))) : (vec n (tuple a b)) (match (tuple u v) ((tuple Nil Nil) Nil) ((tuple (Cons x xs) (Cons y ys)) (Cons (tuple x y) (zip xs ys)))))"))
      [];
    (* the oracle: a non-structural call is still caught *)
    Run.eq ~show:sh (no_decrease (vec ^ "(fn loop ((v : (vec n a))) : int (match v (Nil 0) ((Cons _ _) (loop v))))")) [ "total/no-decrease" ])
