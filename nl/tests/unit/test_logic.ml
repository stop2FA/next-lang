(* The QF_UFLIA logic: sorts, SMT-LIB emission, canonical form (M5; spec 06 §2.1, §2.2, §9). *)
open Nl.Logic

let sort_s = function Int -> "Int" | Bool -> "Bool" | U s -> "U " ^ s

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

(* Run one z3 process on [input]; the verdict lines (sat/unsat/unknown) in order. *)
let z3_verdicts input =
  let ic, oc = Unix.open_process "z3 -in -smt2" in
  output_string oc input;
  close_out oc;
  let out = In_channel.input_all ic in
  ignore (Unix.close_process (ic, oc));
  List.filter (fun l -> l = "sat" || l = "unsat" || l = "unknown") (String.split_on_char '\n' out)

let lines s = String.split_on_char '\n' s

let init () =
  let open Nl in
  Run.register "logic: sorts are monomorphic erased names" (fun () ->
    let lst t = Ty.TCon ({ modpath = []; name = "list" }, [ t ]) in
    let opt t = Ty.TCon ({ modpath = []; name = "option" }, [ t ]) in
    let s t = sort_s (sort_of_ty t) in
    Run.eq (s Ty.int_) "Int";
    Run.eq (s Ty.bool_) "Bool";
    Run.eq (s Ty.string_) "U string";
    Run.eq (s Ty.float_) "U float";
    Run.eq (s (lst Ty.int_)) "U list<int>";
    Run.eq (s (lst (opt Ty.char_))) "U list<option<char>>";
    Run.eq (s (Ty.TCon ({ modpath = [ "M" ]; name = "t" }, [ Ty.int_; Ty.bool_ ]))) "U M.t<int,bool>";
    Run.eq (s (Ty.TTuple [ Ty.int_; Ty.string_ ])) "U tuple<int,string>");
  let lint = U "list<int>" in
  let len x = Measure ("len", Int, [ x ]) in
  let decls = [ ("xs", lint); ("n", Int) ] in
  let hyps = [ Ge (len (Var "xs"), Num 0); Eq (Var "n", len (Var "xs")) ] in
  let goal = Ge (Var "n", Num 0) in
  Run.register "logic: to_smt emits a complete deterministic script" (fun () ->
    let s = to_smt decls hyps goal in
    Run.eq (to_smt decls hyps goal) s;
    List.iter (fun needle -> Run.contains s needle)
      [ "(declare-sort list<int> 0)"; "(declare-const xs list<int>)"; "(declare-const n Int)";
        "(declare-fun len%list<int> (list<int>) Int)"; "(define-fun %in_range ((x Int)) Bool";
        "(declare-fun %mul (Int Int) Int)"; "(declare-fun %div (Int Int) Int)";
        "(declare-fun %rem (Int Int) Int)"; "(assert (>= (len%list<int> xs) 0))";
        "(assert (not (>= n 0)))" ];
    let ls = List.filter (fun l -> l <> "") (lines s) in
    Run.eq (List.nth ls (List.length ls - 2)) "(check-sat)";
    Run.eq (List.nth ls (List.length ls - 1)) "(get-model)");
  Run.register "logic: declarations follow first occurrence, not decls order or names" (fun () ->
    let s = to_smt [ ("n", Int); ("xs", lint); ("unused", Int) ] hyps goal in
    Run.eq (to_smt decls hyps goal) s;
    if Run.(try contains s "unused"; true with Failure _ -> false) then failwith s);
  Run.register "logic: symbols that are not simple or are reserved are made safe" (fun () ->
    let s = to_smt [ ("x'", Int); ("div", Int); ("a|b", Int) ] [ Eq (Var "x'", Var "div") ] (Eq (Var "div", Var "a|b")) in
    Run.contains s "(declare-const |x'| Int)";
    Run.contains s "(declare-const div% Int)";
    Run.contains s "(declare-const |a%7Cb| Int)");
  Run.register "logic: in_range bounds and guarded arithmetic (06 §2.2)" (fun () ->
    Run.eq (to_string (in_range (Var "x"))) "(in_range x)";
    Run.eq (to_string (guarded_arith (Var "v") (Add (Var "x", Var "y"))))
      "(if (in_range (+ x y)) (= v (+ x y)) true)";
    Run.eq (int_range ()) (-(1 lsl 62), (1 lsl 62) - 1);
    let s = to_smt [ ("x", Int) ] [] (in_range (Var "x")) in
    Run.contains s "(and (<= (- 4611686018427387904) x) (<= x 4611686018427387903))");
  Run.register "logic: canonical is stable under binder renaming" (fun () ->
    let ren = function "xs" -> "ys" | "n" -> "m" | v -> v in
    let rec rt = function
      | Var v -> Var (ren v)
      | Measure (f, s, a) -> Measure (f, s, List.map rt a)
      | t -> t
    in
    let rp = function Ge (a, b) -> Ge (rt a, rt b) | Eq (a, b) -> Eq (rt a, rt b) | p -> p in
    let a = to_smt decls hyps goal in
    let b = to_smt [ ("ys", lint); ("m", Int) ] (List.map rp hyps) (rp goal) in
    if a = b then failwith "renamed scripts should differ before canonicalisation";
    Run.eq (canonical b) (canonical a);
    Run.eq (canonical (canonical a)) (canonical a);
    Run.contains (canonical a) "(declare-const %0 list<int>)";
    Run.contains (canonical a) "(declare-const %1 Int)");
  Run.register "logic: canonical keeps hypotheses in generation order (06 §9)" (fun () ->
    let a = canonical (to_smt decls hyps goal) in
    let b = canonical (to_smt decls (List.rev hyps) goal) in
    if a = b then failwith "hypothesis order must be kept");
  Run.register "logic: canonical renames quoted binders like unquoted ones" (fun () ->
    let a = canonical (to_smt [ ("x'", Int) ] [] (Ge (Var "x'", Num 0))) in
    let b = canonical (to_smt [ ("y", Int) ] [] (Ge (Var "y", Num 0))) in
    Run.eq a b);
  Run.register "logic: z3 proves a small obligation (unsat) and refutes a false one (sat)" (fun () ->
    if not (z3_available ()) then print_endline "  skipped: z3 not on PATH"
    else
      let ok = to_smt decls hyps goal in
      let bad = to_smt decls hyps (Gt (Var "n", Num 0)) in
      let fld = to_smt [ ("p", U "pt") ] [ Gt (Field (Var "p", "x", Int), Num 2) ] (Gt (Field (Var "p", "x", Int), Num 1)) in
      let ite = to_smt [ ("x", Int) ] []
          (Ge (Ite (Lt (Var "x", Num 0), Neg (Var "x"), Var "x"), Num 0)) in
      let nl = to_smt [ ("x", Int); ("y", Int); ("b", Bool) ] [ Holds (Var "b"); Iff (Holds (Var "b"), Eq (Var "x", Num 3)) ]
          (Eq (MulU (Var "x", Var "y"), MulU (Num 3, Var "y"))) in
      let input = String.concat "(reset)\n" [ ok; bad; fld; ite; nl ] in
      Run.eq ~show:(String.concat ",") (z3_verdicts input) [ "unsat"; "sat"; "unsat"; "unsat"; "unsat" ]);
  Run.register "logic: / and mod are OCaml truncating, checked against z3 (06 §2.2)" (fun () ->
    if not (z3_available ()) then print_endline "  skipped: z3 not on PATH"
    else
      let xs = [ -7; -1; 0; 1; 7 ] and ks = [ -3; -1; 1; 3 ] in
      let cases = List.concat_map (fun x -> List.map (fun k -> (x, k)) ks) xs in
      (* For each pair: a = x |- (a / k) = x / k, and a = x |- (a mod k) = x mod k. *)
      let script (x, k) =
        [ to_smt [ ("a", Int) ] [ Eq (Var "a", Num x) ] (Eq (Div (Var "a", k), Num (x / k)));
          to_smt [ ("a", Int) ] [ Eq (Var "a", Num x) ] (Eq (Mod (Var "a", k), Num (x mod k))) ]
      in
      let input = String.concat "(reset)\n" (List.concat_map script cases) in
      let got = z3_verdicts input in
      Run.eq (List.length got) (2 * List.length cases);
      List.iteri
        (fun i v ->
          if v <> "unsat" then
            let x, k = List.nth cases (i / 2) in
            failwith (Printf.sprintf "%d %s %d: z3 says %s" x (if i mod 2 = 0 then "/" else "mod") k v))
        got)

let init_get_model () =
  let open Nl in
  let has_model t = List.mem "(get-model)" (String.split_on_char '\n' t) in
  Run.register "logic: (get-model) is emitted by default and omitted with ~model:false" (fun () ->
    let g = Logic.Ge (Logic.Var "x", Logic.Num 0) in
    let d = [ ("x", Logic.Int) ] in
    if not (has_model (Logic.to_smt d [] g)) then failwith "default must ask for a model";
    let t = Logic.to_smt ~model:false d [] g in
    if has_model t then failwith t;
    Run.eq (Logic.to_smt ~model:false d [] g) t;
    let ls = List.filter (fun l -> l <> "") (String.split_on_char '\n' t) in
    Run.eq (List.nth ls (List.length ls - 1)) "(check-sat)")

(* ground multiplication axiom instances *)
let init_mul () =
  let open Nl in
  let a = Var "a" and b = Var "b" in
  let m = MulU (a, b) in
  Run.register "mul: instances are ground and ordered" (fun () ->
    let hyps = [ Le (a, Num 5); Ge (a, Num 1); Le (b, Num 7); Ge (b, Num 2) ] in
    let goal = Ge (m, Num 0) in
    let expected =
      [ Eq (m, MulU (b, a));
        Imp (Eq (a, Num 0), Eq (m, Num 0)); Imp (Eq (b, Num 0), Eq (m, Num 0));
        Imp (Eq (a, Num 1), Eq (m, b)); Imp (Eq (b, Num 1), Eq (m, a));
        Imp (And [ Ge (a, Num 0); Ge (b, Num 0) ], Ge (m, Num 0)); Imp (And [ Ge (a, Num 0); Le (b, Num 0) ], Le (m, Num 0));
        Imp (And [ Le (a, Num 0); Ge (b, Num 0) ], Le (m, Num 0)); Imp (And [ Le (a, Num 0); Le (b, Num 0) ], Ge (m, Num 0));
        Imp (And [ Gt (a, Num 0); Gt (b, Num 0) ], Gt (m, Num 0));
        Imp (And [ Ge (a, Num 0); Ge (b, Num 1) ], Ge (m, a)); Imp (And [ Ge (b, Num 0); Ge (a, Num 1) ], Ge (m, b));
        Imp (And [ Ge (a, Num 0); Ge (b, Num 0); Le (a, Num 5); Le (b, Num 7) ], Le (m, Num 35));
        Imp (And [ Ge (a, Num 0); Ge (b, Num 0); Ge (a, Num 1); Ge (b, Num 2) ], Ge (m, Num 2)) ]
    in
    let got = Mulax.instances hyps goal in
    Run.eq ~show:(fun l -> String.concat "\n" (List.map to_string l)) got expected;
    Run.eq (List.length got) 14;
    (* a lower bound A'·B' = 0 duplicates the sign instance and is left out *)
    let zero = Mulax.instances [ Le (a, Num 5); Ge (a, Num 0); Le (b, Num 7); Ge (b, Num 2) ] goal in
    Run.eq (List.length zero) 13;
    if List.exists (function Imp (And [ _; _; _; _ ], Ge (m', _)) -> m' = m | _ -> false) zero then failwith "a zero lower-bound instance";
    (* ground: the logic has no quantifier, and every instance is QF_UFLIA that z3 accepts *)
    if z3_available () then
      Run.eq ~show:(String.concat ",") (z3_verdicts (to_smt [ ("a", Int); ("b", Int) ] (hyps @ got) goal)) [ "unsat" ]);
  Run.register "mul: cap at 64" (fun () ->
    let ps = List.init 20 (fun i -> Ge (MulU (Var (Printf.sprintf "x%d" i), Var (Printf.sprintf "y%d" i)), Num 0)) in
    let got = Mulax.instances [] (And ps) in
    if List.length got > 64 then failwith (Printf.sprintf "%d instances" (List.length got));
    Run.eq (List.length got) 64);
  Run.register "mul: an overflowing literal bound is skipped" (fun () ->
    let big = 4294967296 in
    let hyps = [ Ge (a, Num big); Ge (b, Num big) ] in
    let got = Mulax.instances hyps (Ge (m, Num 0)) in
    Run.eq (List.length got) 12;
    let hyps = [ Ge (a, Num 3); Ge (b, Num 2); Le (a, Num 4) ] in
    match List.rev (Mulax.instances hyps (Ge (m, Num 0))) with
    | last :: _ -> Run.eq (to_string last) "(=> (and (>= a 0) (>= b 0) (>= a 3) (>= b 2)) (>= (mul a b) 6))"
    | [] -> failwith "no instances");
  Run.register "mul: monotonicity across products sharing an operand" (fun () ->
    let c = Var "c" in
    let got = Mulax.instances [] (Le (MulU (a, b), MulU (a, c))) in
    if not (List.mem (Imp (And [ Ge (a, Num 0); Le (b, c) ], Le (MulU (a, b), MulU (a, c)))) got) then
      failwith (String.concat "\n" (List.map to_string got));
    if z3_available () then
      Run.eq ~show:(String.concat ",")
        (z3_verdicts (to_smt [ ("a", Int); ("b", Int); ("c", Int) ] ([ Ge (a, Num 0); Le (b, c) ] @ got) (Le (MulU (a, b), MulU (a, c)))))
        [ "unsat" ])
