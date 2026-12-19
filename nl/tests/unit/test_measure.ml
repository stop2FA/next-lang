(* Measures, preds, qualifiers and invariants are typed tops (M5; spec 06 §2.4, §3, §7.5). *)
open Nl.Tast

let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")

let sum_of = "(measure sum-of ((l : (list int))) : int\n  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))\n"

let refine_msgs src =
  List.filter_map
    (fun (d : Nl.Diag.t) -> if d.code = "refine/bad-measure" then Some d.message else None)
    (Testlib.diags src)

let emit src =
  match Nl.Emit_file.file (Testlib.tast_file ~name:"t" src) with
  | Ok o -> o.ml
  | Error ds -> failwith (Nl.Diag.code (List.hd ds))

let contains hay needle =
  let n = String.length needle in
  let rec go i = i + n <= String.length hay && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let bad name src msg = Run.register ("measure: " ^ name) (fun () -> strs (refine_msgs src) [ msg ])

let init () =
  Run.register "measure: Example 2 sum-of typechecks and is callable" (fun () ->
    let src = sum_of ^ "(fn total ((xs : (list int))) : int (sum-of xs))" in
    strs (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ TMeasure m; TFn [ _ ] ] ->
        Run.eq (Nl.Ty.to_string m.scheme.body) "(-> (list int) int)";
        Run.eq m.recursive true
    | _ -> failwith "expected TMeasure then TFn");
  Run.register "measure: emitted as a recursive function" (fun () ->
    let ml = emit (sum_of ^ "(fn total ((xs : (list int))) : int (sum-of xs))") in
    if not (contains ml "let rec sum_of") then failwith ml;
    if not (contains ml "sum_of xs") then failwith ml);
  Run.register "measure: a non-recursive measure is a plain let" (fun () ->
    let ml = emit "(type pt (record (x : int)))\n(measure px ((p : pt)) : int (match p ({x} x)))" in
    if contains ml "let rec px" || not (contains ml "let px") then failwith ml);
  bad "two parameters, the first not structural" "(measure m ((a : int) (b : int)) : int (match a (_ 0)))"
    "a measure's first parameter must be a variant, record or list";
  bad "body is not a match" "(measure m ((a : (list int))) : int (+ 1 1))" "a measure body is a single match on its parameter";
  bad "match on something else" "(measure m ((a : (list int)) ) : int (match 1 (_ 0)))"
    "a measure body is a single match on its parameter";
  bad "recursion on a non-pattern variable"
    "(measure m ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (m l)))))"
    "arm applies `m` to `l`, which is not a pattern variable of this arm";
  bad "result sort float" "(measure m ((l : (list int))) : float (match l ([] 0.0) ((:: _ _) 1.0)))"
    "result sort must be int, bool or a declared type";
  Run.register "measure: recursion on a pattern variable is accepted" (fun () ->
    strs (refine_msgs sum_of) []);
  Run.register "measure: bool result and declared-type result are accepted" (fun () ->
    strs
      (refine_msgs
         "(type k (| A B))\n(type ks (| (One k) (Two k k)))\n(measure empty ((l : (list int))) : bool (match l ([] true) ((:: _ _) false)))\n(measure kind ((x : ks)) : k (match x ((One a) a) ((Two a _) a)))")
      []);
  Run.register "measure: bad-measure fails the check" (fun () ->
    let a = Testlib.diags "(measure m ((a : int) (b : int)) : int (match a (_ 0)))" in
    if not (List.exists (fun (d : Nl.Diag.t) -> d.code = "refine/bad-measure" && Nl.Diag.is_error d) a) then failwith "no error");
  Run.register "pred: body typed bool in its binder scope" (fun () ->
    strs (Testlib.codes "(pred pos ((x : int)) (> x 0))") [];
    match fst (Testlib.check "(pred pos ((x : int)) (> x 0))") with
    | [ TPred { name = "pos"; params = [ ("x", _) ]; _ } ] -> ()
    | _ -> failwith "expected TPred");
  Run.register "pred: an int body is type/mismatch" (fun () ->
    strs (Testlib.codes "(pred pos ((x : int)) (+ x 1))") [ "type/mismatch" ]);
  Run.register "qualifier: typed bool; int body is type/mismatch" (fun () ->
    match fst (Testlib.check "(qualifier le ((v : int) (x : int)) (<= v x))") with
    | [ TQualifier { name = "le"; params = [ _; _ ]; _ } ] ->
        strs (Testlib.codes "(qualifier le ((v : int) (x : int)) (+ v x))") [ "type/mismatch" ]
    | _ -> failwith "expected TQualifier");
  Run.register "invariant: typed bool, named by the binder's type" (fun () ->
    let t = "(type pt (record (x : int)))\n" in
    (match fst (Testlib.check (t ^ "(invariant ((p : pt)) (<= 0 (. p x)))")) with
    | [ _; TInvariant { name = "pt"; params = [ ("p", _) ]; _ } ] -> ()
    | _ -> failwith "expected TInvariant");
    strs (Testlib.codes (t ^ "(invariant ((p : pt)) (. p x))")) [ "type/mismatch" ]);
  Run.register "pred, qualifier and invariant emit nothing" (fun () ->
    let ml =
      emit
        "(type pt (record (x : int)))\n(pred pos ((x : int)) (> x 0))\n(qualifier le ((v : int) (x : int)) (<= v x))\n(invariant ((p : pt)) (<= 0 (. p x)))"
    in
    if contains ml "pos" || contains ml "le " then failwith ml);
  let conn_sig = "(sig (type t) (measure size ((c : t)) : int) (invariant ((c : t)) (<= 0 (size c))) (val mk : (-> int t)))" in
  let conn_body = "(type t (record (n : int)))\n (measure size ((c : t)) : int (match c ({n} n)))\n (fn mk ((n : int)) : t {n n})" in
  Run.register "sig measure and invariant pair with the body definition" (fun () ->
    strs (Testlib.codes (Printf.sprintf "(module M\n %s\n %s)" conn_sig conn_body)) [];
    let ml = emit (Printf.sprintf "(module M\n %s\n %s)" conn_sig conn_body) in
    if not (contains ml "val size") || not (contains ml "let size") then failwith ml);
  Run.register "sig measure without a definition is type/missing-item" (fun () ->
    strs
      (Testlib.codes
         "(module M\n (sig (type t) (measure size ((c : t)) : int))\n (type t (record (n : int))))")
      [ "type/missing-item" ]);
  Run.register "sig invariant body is typed bool" (fun () ->
    strs
      (Testlib.codes
         "(module M\n (sig (type t) (measure size ((c : t)) : int) (invariant ((c : t)) (size c)))\n (type t (record (n : int)))\n (measure size ((c : t)) : int (match c ({n} n))))")
      [ "type/mismatch" ])

let init_total () =
  Run.register "measure: Total checks a measure like any fn" (fun () ->
    strs
      (Testlib.total_codes "(measure m ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (m l)))))")
      [ "total/no-decrease" ];
    strs (Testlib.total_codes sum_of) [])

let forest =
  "(type tree (| (Leaf int) (Node int (list tree))))\n\
   (measure size ((t : tree)) : int (match t ((Leaf _) 1) ((Node _ f) (+ 1 (size-forest f)))))\n\
   (measure size-forest ((f : (list tree))) : int (match f ([] 0) ((:: h r) (+ (size h) (size-forest r)))))\n"

let init_mutual () =
  Run.register "measure: mutually recursive measures pass" (fun () -> strs (refine_msgs forest) []);
  Run.register "measure: condition 3 covers another measure, printing the argument" (fun () ->
    let src = Str.global_replace (Str.regexp_string "(size h)") "(size (Leaf 1))" forest in
    strs (refine_msgs src)
      [ "arm applies `size` to `(Leaf 1)`, which is not a pattern variable of this arm" ])

let init_module_names () =
  let src =
    "(measure cnt ((xs : (list int))) : int (match xs ([] 0) ((:: _ t) (+ 1 (cnt t)))))\n\
     (module M\n  (sig (val cnt : (-> int int)))\n  (fn cnt ((x : int)) : int (+ x 1)))"
  in
  Run.register "measure: a same-named fn in another module is not a measure" (fun () -> strs (refine_msgs src) []; strs (Testlib.codes src) []);
  Run.register "measure: condition 3 inside a module" (fun () ->
    let src =
      "(type tree (| (Leaf int) (Node int (list tree))))\n(module M\n (measure size ((t : tree)) : int (match t ((Leaf _) 1) ((Node _ _) (+ 1 (size (Leaf 1)))))))"
    in
    let msg = [ "arm applies `size` to `(Leaf 1)`, which is not a pattern variable of this arm" ] in
    strs (refine_msgs src) msg)

(* names in arm bodies resolve by binding; reserved prelude names. *)
let init_len_name () =
  bad "a program fn called in an arm"
    "(fn len ((l : (list int))) : int -5)\n(measure m ((l : (list int))) : int (match l ([] 0) ((:: _ t) (len t))))"
    "arm calls `len`, which is not a measure";
  bad "a function-typed pattern variable called in an arm"
    "(type w (| (W (-> (list int) int) (list int))))\n(measure m ((x : w)) : int (match x ((W len l) (len l))))"
    "arm calls `len`, which is not a measure";
  bad "a top-level measure named len" "(measure len ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (len t)))))"
    "measure name `len` is reserved for the prelude measure";
  bad "a top-level measure named slen" "(measure slen ((l : (list int))) : int (match l (_ 0)))"
    "measure name `slen` is reserved for the prelude measure";
  Run.register "measure: a module measure may be named len; prelude grammar functions are allowed" (fun () ->
    strs
      (refine_msgs
         "(module M (measure len ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ (Int.abs (List.length t)) (len t))))))")
      [])

(* a measure arm may multiply two non-literals; a non-literal divisor is outside the grammar *)
let init_mul () =
  let line = "(type line (record (qty : int) (unit_price : int)))\n" in
  Run.register "mul: measure may multiply" (fun () ->
    strs (refine_msgs (line ^ "(measure line_total ((l : line)) : int (match l ({qty unit_price} (* qty unit_price))))")) [];
    match refine_msgs (line ^ "(measure bad ((l : line)) : int (match l ({qty unit_price} (/ qty unit_price))))") with
    | [ m ] -> if not (contains m "divisor `unit_price`") || contains m "nonlinear" then failwith m
    | ms -> failwith (String.concat " | " ms));
  (* parametric measures: a structural first parameter, scalar extras passed
     through unchanged by the recursion *)
  let codes = Testlib.codes and msgs = refine_msgs in
  let reg name f = Run.register name f in
  reg "param: two parameters accepted" (fun () ->
    strs (codes "(measure all_le ((l : (list int)) (k : int)) : bool (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))") []);
  reg "param: recursive call must pass extras unchanged" (fun () ->
    strs (msgs "(measure m ((l : (list int)) (k : int)) : int (match l ([] 0) ((:: h t) (+ h (m t (+ k 1))))))")
      [ "recursive application of `m` must pass its extra parameters unchanged" ]);
  reg "param: an extra shadowed by a pattern variable is not passed through" (fun () ->
    (* the arm's [h] is the pattern variable, so (m t h) passes the head, not the extra [h] *)
    strs (msgs "(measure m ((l : (list int)) (h : int)) : bool (match l ([] true) ((:: h t) (m t h))))")
      [ "recursive application of `m` must pass its extra parameters unchanged" ]);
  reg "param: extra parameter sort" (fun () ->
    strs (msgs "(measure m ((l : (list int)) (k : (list int))) : int (match l ([] 0) ((:: h t) (m t k))))")
      [ "extra measure parameter `k` must be `int`, `bool` or a declared type" ]);
  reg "param: first parameter structural" (fun () ->
    strs (msgs "(measure m ((k : int) (l : (list int))) : int (match l ([] 0) ((:: h t) 1)))")
      [ "a measure's first parameter must be a variant, record or list" ]);
  reg "param: a recursive call passing another variable is rejected" (fun () ->
    strs (msgs "(measure m ((l : (list int)) (j : int) (k : int)) : int (match l ([] 0) ((:: h t) (+ h (m t k j)))))")
      [ "recursive application of `m` must pass its extra parameters unchanged" ]);
  reg "param: another parametric measure takes any grammar term as extra" (fun () ->
    strs
      (codes
         "(measure all_le ((l : (list int)) (k : int)) : bool (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))\n\
          (measure ok ((l : (list int)) (b : int)) : bool (match l ([] true) ((:: h t) (all_le t (+ b h)))))")
      []);
  reg "param: a declared-type extra is accepted" (fun () ->
    strs (codes "(type color (| Red Green))\n(measure has ((l : (list color)) (c : color)) : bool (match l ([] false) ((:: h t) (or (= h c) (has t c)))))") []);
  reg "param: a predicate passes the extra arguments" (fun () ->
    let m = "(measure all_le ((l : (list int)) (k : int)) : bool (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))\n" in
    strs (Testlib.refine_codes (m ^ "(fn f ((l : {l : (list int) | (all_le l 3)})) : int 0)")) [];
    match List.filter (fun (d : Nl.Diag.t) -> d.code = "refine/bad-pred") (Testlib.refine_diags (m ^ "(fn f ((l : {l : (list int) | (all_le l)})) : int 0)")) with
    | [ d ] -> Run.eq d.message "measure `all_le` takes 1 extra argument"
    | ds -> failwith (String.concat " | " (List.map (fun (d : Nl.Diag.t) -> d.message) ds)))
