(* Tests of the lints of 10 §4, beginning with the expression lints lint/shell-argv and
   lint/secret-literal. *)

let strict_only_codes =
  [ "lint/float-eq"; "lint/epsilon-compare"; "lint/wildcard-sum-arm"; "lint/sentinel-zero"; "lint/unused-field"; "lint/float-clock" ]

let lint_codes ~strict src =
  List.filter_map
    (fun (d : Nl.Diag.t) -> if Nl.Diag.phase d = "lint" then Some d.code else None)
    (Testlib.diags ~strict src)

(* the lint codes, the same with and without --strict (lint/shell-argv and lint/secret-literal are
   default-on) *)
let lcodes src =
  let a = lint_codes ~strict:false src and b = lint_codes ~strict:true src in
  (* the strict lints are --strict only: this helper is for the default-on ones *)
  let b = List.filter (fun c -> not (List.mem c strict_only_codes)) b in
  Run.eq (src, a) (src, b);
  a

let count code src = List.length (List.filter (( = ) code) (lcodes src))
let shell = count "lint/shell-argv"
let secret = count "lint/secret-literal"
let contains s sub = try ignore (Str.search_forward (Str.regexp_string sub) s 0); true with Not_found -> false

let fn_list body = "(fn f ((s : string)) : (list string) " ^ body ^ ")"

let init () =
  (* the (lint-allow NAME ..) names are exactly the lints the pass fires *)
  Run.register "lint_expr: lint_names are the declaration and expression lints" (fun () ->
    let sort = List.sort_uniq compare in
    Run.eq ~show:(String.concat ",") (sort Nl.Expand.lint_names) (sort (Nl.Lint.decl_lints @ List.map fst Nl.Lint.expr_lints));
    Run.eq (List.length Nl.Expand.lint_names) (List.length Nl.Lint.decl_lints + List.length Nl.Lint.expr_lints);
    (* thirty-six lint names, each described in 10 §4 *)
    Run.eq (List.length Nl.Expand.lint_names) 36;
    (* lint/ambient-clock and lint/unmarked-request are reported at .nli items:
       an .nli item has no lint-allow slot; the fix is the attribute *)
    Run.eq (List.mem "ambient-clock" Nl.Expand.lint_names) false;
    Run.eq (List.mem "float-time" Nl.Expand.lint_names && List.mem "float-clock" Nl.Expand.lint_names) true);
  Run.register "lint_expr: shell_argv_fires" (fun () ->
    Run.eq (shell (fn_list "[\"sh\" \"-c\" (^ \"convert \" s)]")) 1;
    Run.eq (shell (fn_list "[\"sh\" \"-c\" \"ls\"]")) 0;
    Run.eq (shell (fn_list "(:: \"sh\" (:: \"-c\" (:: s [])))")) 1;
    Run.eq (shell (fn_list "[\"bash\" \"-C\" s]")) 1;
    Run.eq (shell (fn_list "[\"cmd\" \"/c\" s]")) 1;
    (* "-C"/"/c"/"-e" only after a shell or interpreter; "-c" after anything *)
    Run.eq (shell (fn_list "[\"git\" \"-C\" s \"status\"]")) 0;
    Run.eq (shell (fn_list "[\"grep\" \"-e\" s]")) 0;
    Run.eq (shell (fn_list "[\"/usr/bin/perl\" \"-e\" s]")) 1;
    Run.eq (shell (fn_list "[\"tool\" \"-c\" s]")) 1;
    Run.eq (shell (fn_list "(:: \"sh\" [\"-c\" s])")) 1;
    Run.eq (shell "(fn f ((r : (list string))) : (list string) (:: \"sh\" (:: \"-c\" r)))") 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/shell-argv") (Testlib.diags (fn_list "[\"sh\" \"-c\" s]")) with
     | [ d ] -> Run.eq (contains d.message "a non-literal argument follows `-c`") true
     | _ -> failwith "shell-argv message");
    let allowed = "(fn f ((s : string)) : (list string) (lint-allow shell-argv \"fixture\") [\"sh\" \"-c\" s])" in
    Run.eq (shell allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed 1;
    Run.eq (Nl.Driver.analyse ~strict:true ~file:"t.nl" allowed).trust.lint_allowed 1);
  Run.register "lint_expr: secret_literal_fires" (fun () ->
    let v lit = "(val k : string \"" ^ lit ^ "\")" in
    Run.eq (secret (v "sk_live_xxxx-xxxx-xxxx-xxxx-xxxx")) 1;
    Run.eq (secret (v "use sk_live_ keys")) 0;
    Run.eq (secret (v "-----BEGIN RSA PRIVATE KEY-----")) 1;
    Run.eq (secret (v "x -----BEGIN RSA PRIVATE KEY-----")) 1;
    Run.eq (secret (v "password=hunter2hunter2")) 1;
    Run.eq (secret (v "user=a&PASSWORD=hunter2hunter2")) 1;
    Run.eq (secret (v "password=abc")) 0;
    Run.eq (secret "(val k : Secret.t (Secret.of-string \"x\"))") 1;
    Run.eq (secret "(fn f ((s : string)) : Secret.t (Secret.of-string s))") 0;
    (* one warning, not two, for a credential-shaped literal under Secret.of-string *)
    Run.eq (secret "(val k : Secret.t (Secret.of-string \"sk_live_xxxx-xxxx-xxxx-xxxx-xxxx\"))") 1;
    Run.eq (secret "(val k : string \"\")\n(test \"t\" (= \"sk_live_xxxx-xxxx-xxxx-xxxx-xxxx\" k))") 1;
    Run.eq (secret (v "AKIAIOSFODNN7EXAMPLE")) 1;
    Run.eq (secret (v "AKIA")) 0;
    Run.eq (List.mem "sk_live_" Nl.Lint.secret_prefixes && List.mem "-----BEGIN" Nl.Lint.secret_substrings) true;
    let allowed = "(val k : Secret.t (lint-allow secret-literal \"fixture\") (Secret.of-string \"x\"))" in
    Run.eq (secret allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed 1;
    (* a pattern literal is no special case *)
    Run.eq (secret "(val r : Regex.t (Regex.of-text \"token=[a-z0-9]+\"))") 1);
  Run.register "lint_expr: test_bodies_exempt" (fun () ->
    Run.eq (shell "(val k : string \"x\")\n(test \"t\" (= [\"sh\" \"-c\" k] []))") 0;
    Run.eq (shell "(val k : (list string) [\"sh\" \"-c\" (^ \"a\" \"b\")])\n(test \"t\" (= [\"sh\" \"-c\" (^ \"a\" \"b\")] k))") 1;
    Run.eq (shell "(val k : string \"x\")\n(property \"p\" ((n (Gen.int-range 0 3))) (= [\"sh\" \"-c\" (Int.to_string n)] []))") 0);
  Run.register "lint_expr: derived_excluded" (fun () ->
    let src = "(type r (record (a : string) (b : int)) (derive yojson sexp show eq))\n(fn f ((x : r)) : int (+ (String.length (. x a)) (. x b)))" in
    Run.eq (List.length (Testlib.diags src)) 0;
    Run.eq (List.length (Testlib.diags ~strict:true src)) 0);
  Run.register "lint_expr: macro_arguments_linted" (fun () ->
    Run.eq (shell "(fn h ((b : bool) (s : string) (r : (ref (list string)))) : unit (when b (set! r [\"sh\" \"-c\" s])))") 1;
    Run.eq
      (shell "(defmacro m :usage \"(m x)\" ((_ x) [\"sh\" \"-c\" x]))\n(fn k ((s : string)) : (list string) (m s))")
      0);
  Run.register "lint_expr: nested_lambda_carrier" (fun () ->
    let src =
      "(fn f ((s : string)) : (list (list string)) (lint-allow shell-argv \"r\")\n\
      \  (List.map (lambda ((x : string)) [\"sh\" \"-c\" x]) [s]))"
    in
    Run.eq (shell src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1;
    Run.eq (shell "(fn f ((s : string)) : (list (list string)) (List.map (lambda ((x : string)) [\"sh\" \"-c\" x]) [s]))") 1);
  Run.register "lint_expr: ill_typed_skips_expr_lints" (fun () ->
    let src = "(fn f ((s : string)) : (list string) [\"sh\" \"-c\" s])\n(fn g ((a : bool) (b : bool)) : int \"no\")\n(type t (record (p : bool) (q : bool)))" in
    Run.eq (List.sort compare (Testlib.codes src)) [ "lint/bool-pair"; "type/mismatch" ];
    let fixed = "(fn f ((s : string)) : (list string) [\"sh\" \"-c\" s])\n(fn g ((a : bool) (b : bool)) : int 0)\n(type t (record (p : bool) (q : bool)))" in
    Run.eq (List.sort compare (Testlib.codes fixed)) [ "lint/bool-pair"; "lint/shell-argv" ]);
  Run.register "lint_expr: parse_family and nl_name" (fun () ->
    let tops, _ = Testlib.check "(fn f ((s : string)) : (option int) (Int.of_string? s))" in
    let names = ref [] in
    List.iter
      (function
        | Nl.Tast.TFn fs ->
            List.iter (fun (fn : Nl.Tast.fn) -> Nl.Infer.iter_expr (fun e -> Option.iter (fun n -> names := n :: !names) (Nl.Lint.nl_name e)) fn.body) fs
        | _ -> ())
      tops;
    Run.eq ~show:(String.concat ",") !names [ "Int.of_string?" ];
    List.iter (fun n -> Run.eq (n, Nl.Lint.in_parse_family n) (n, true)) [ "Int.of_string?"; "Float.of_string?"; "Req.to-int?"; "Secret.of-env?"; "Decimal.parse-cents?"; "M.order-of-yojson"; "t-of-req-json" ];
    List.iter (fun n -> Run.eq (n, Nl.Lint.in_parse_family n) (n, false)) [ "String.index?"; "List.find?"; "Decimal.parse-cents" ])

let init_decl () =
  Run.register "lint_expr: decl_of" (fun () ->
    match Nl.Driver.check_source ~file:"t.nl" "(type c (| A B C))\n(module M (type d (| X (Y int))))" with
    | Some f, _ ->
        let d = Nl.Lint.decl_of f in
        let ctors p = match d p with Some (Nl.Ast.Variant (cs, _)) -> List.map fst cs | Some _ -> [ "?" ] | None -> [] in
        Run.eq (ctors { Nl.Ty.modpath = []; name = "c" }) [ "A"; "B"; "C" ];
        Run.eq (ctors { Nl.Ty.modpath = [ "M" ]; name = "d" }) [ "X"; "Y" ];
        Run.eq (ctors { Nl.Ty.modpath = [ "Sexp" ]; name = "t" }) [ "Atom"; "List" ];
        Run.eq (List.length (ctors { Nl.Ty.modpath = [ "Yojson"; "Safe" ]; name = "view" })) 7;
        Run.eq (ctors { Nl.Ty.modpath = [ "Eio"; "Process" ]; name = "failure" }) [ "Missing"; "Failed"; "Signaled"; "Not-run" ];
        Run.eq (ctors { Nl.Ty.modpath = []; name = "nope" }) []
    | None, _ -> failwith "did not type")

(* secret literals and argv carriers: prefixes, derived vals, modules, functors, tests *)
let init_carriers () =
  Run.register "lint_expr: bare prefix and query values" (fun () ->
    let v lit = "(val k : string \"" ^ lit ^ "\")" in
    Run.eq (secret "(fn f ((k : string)) : bool (String.starts_with? k \"sk_live_\"))") 0;
    List.iter (fun l -> Run.eq (l, secret (v l)) (l, 0)) [ "sk_live_"; "ghp_"; "ya29."; "sk_live_xxx"; "/api?token=abc&format=json"; "a=1;secret=x;b=2" ];
    List.iter (fun l -> Run.eq (l, secret (v l)) (l, 1)) [ "sk_live_xxxx-xxxx-xxxx-xxxx-xxxx"; "ghp_abcdefgh12"; "/api?token=abcdefgh12&format=json" ];
    Run.eq (Nl.Lint.secret_substrings = Nl.Lint.secret_begin :: Nl.Lint.secret_assignments) true);
  Run.register "lint_expr: derived val not a root" (fun () ->
    let a = Nl.Driver.analyse ~file:"t.nl" "(type r (record (a : string)) (derive gen))" in
    match a.tast with
    | Some f ->
        Run.eq (List.length (Nl.Lint.roots ~site:a.site f)) 0;
        Run.eq (List.length (Nl.Lint.roots f) > 0) true
    | None -> failwith "did not type");
  Run.register "lint_expr: carriers in modules and functors" (fun () ->
    let g allow = "(fn g ((s : string)) : (list string)" ^ (if allow then " (lint-allow shell-argv \"r\")" else "") ^ " [\"sh\" \"-c\" s])" in
    let functor_ allow = "(functor F ((X : (sig (type t)))) " ^ g allow ^ ")" in
    let nested allow = "(module A (module B " ^ g allow ^ "))" in
    Run.eq (shell (functor_ false)) 1;
    Run.eq (shell (functor_ true)) 0;
    Run.eq (shell (nested false)) 1;
    Run.eq (shell (nested true)) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" (nested true)).trust.lint_allowed 1);
  Run.register "lint_expr: test in a module, requires root, template secret" (fun () ->
    Run.eq (shell "(module A (val k : string \"x\") (test \"t\" (= [\"sh\" \"-c\" k] [])))") 0;
    Run.eq (secret "(module A (val k : string \"x\") (test \"t\" (= \"sk_live_xxxx-xxxx-xxxx-xxxx-xxxx\" k)))") 1;
    Run.eq (secret "(fn g ((s : string)) : int (requires (<> s \"sk_live_xxxx-xxxx-xxxx-xxxx-xxxx\")) 0)") 1;
    Run.eq (secret "(defmacro m :usage \"(m)\" ((_) \"sk_live_xxxx-xxxx-xxxx-xxxx-xxxx\"))\n(val k : string (m))") 0);
  (* a known non-case: (@ ..) is not followed through; the literal list ends at "-c" *)
  Run.register "lint_expr: append is not an argv chain" (fun () ->
    Run.eq (shell "(fn f ((rest : (list string))) : (list string) (@ [\"sh\" \"-c\"] rest))") 0)

(* the five default-on semantic lints *)
let parse_failure = count "lint/default-on-parse-failure"
let catch_init = count "lint/catch-discarded-at-init"
let drop = count "lint/silent-drop"
let vacuous = count "lint/vacuous-guard"
let veq = count "lint/variant-eq"

(* strict-only counts: the lints with a --strict form differ *)
let strict_only code src =
  let n b = List.length (List.filter (( = ) code) (lint_codes ~strict:b src)) in
  (n false, n true)

let order = "(type order (record (a : string) (b : int)) (derive yojson))\n"

let init_parse_drop () =
  Run.register "lint_expr: default_on_parse_failure" (fun () ->
    let f body = "(fn f ((s : string) (xs : (list int))) : int " ^ body ^ ")" in
    Run.eq (parse_failure (f "(Option.value (Int.of_string? s) 0)")) 1;
    Run.eq (parse_failure (f "(Option.value (List.head? xs) 0)")) 0;
    Run.eq (parse_failure (f "(Option.fold 0 (lambda ((n : int)) n) (Int.of_string? s))")) 1;
    Run.eq (strict_only "lint/default-on-parse-failure" (f "(match (Int.of_string? s) ((Some n) n) (None 0))")) (0, 1);
    Run.eq
      (strict_only "lint/default-on-parse-failure"
         "(fn f ((s : string)) : (option int) (match (Int.of_string? s) ((Some n) (Some n)) (None None)))")
      (0, 0);
    let g d = order ^ "(val default-r : order {a \"x\" b 1})\n(fn g ((j : Yojson.Safe.t)) : order (Result.value (order-of-yojson j) " ^ d ^ "))" in
    Run.eq (parse_failure (g "default-r")) 0;
    Run.eq (parse_failure (g "{a \"\" b 0}")) 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/default-on-parse-failure") (Testlib.diags (f "(Option.value (Int.of_string? s) 0)")) with
     | [ d ] -> Run.eq (contains d.message "a parse failure of `Int.of_string?` becomes `0` silently") true
     | _ -> failwith "parse-failure message"));
  Run.register "lint_expr: catch_discarded_at_init" (fun () ->
    let nli = "(val load? : (-> string (option int)) (shim \"int_of_string_opt\") (catch))\n" in
    let go src =
      let d = Testlib.temp_dir "nl-lint" "" in
      Out_channel.with_open_bin (Filename.concat d "m.nli") (fun oc -> output_string oc nli);
      let ds = snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src) in
      List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "lint") ds |> List.map (fun (d : Nl.Diag.t) -> d.code)
    in
    let imp = "(import M (ocaml \"m.nli\"))\n" in
    Run.eq (go (imp ^ "(val cfg : int (Option.value (M.load? \"x\") 0))")) [ "lint/catch-discarded-at-init" ];
    Run.eq (go (imp ^ "(val cfg : int (match (M.load? \"x\") ((Some n) n) (None 0)))")) [ "lint/catch-discarded-at-init" ];
    Run.eq (go (imp ^ "(fn f ((s : string)) : int (Option.value (M.load? s) 0))")) []);
  Run.register "lint_expr: silent_drop" (fun () ->
    let js = "(fn f ((js : (list Yojson.Safe.t))) : (list order) " in
    Run.eq
      (drop (order ^ js ^ "(List.filter_map (lambda ((j : Yojson.Safe.t)) (match (order-of-yojson j) ((Ok o) (Some o)) ((Error _) None))) js))"))
      1;
    Run.eq (drop "(fn f ((xs : (list int))) : (list int) (List.filter_map (lambda ((x : int)) (if (> x 0) (Some x) None)) xs))") 0;
    Run.eq
      (drop (order ^ "(fn dec ((j : Yojson.Safe.t)) : (option order) (match (order-of-yojson j) ((Ok o) (Some o)) ((Error _) None)))\n"
             ^ js ^ "(List.filter_map dec js))"))
      0);
  Run.register "lint_expr: vacuous_guard" (fun () ->
    Run.eq (vacuous "(fn f ((s : string)) : bool (String.ends_with? s \"\"))") 1;
    Run.eq (vacuous "(fn f ((r : Req.text)) : bool (Req.starts-with? r \"\"))") 1;
    Run.eq (vacuous "(fn f ((s : string)) : bool (String.ends_with? s \".nl\"))") 0);
  Run.register "lint_expr: variant_eq" (fun () ->
    let st = "(type st (| Open Busy Closed (Partial int)))\n" in
    Run.eq (veq (st ^ "(fn f ((s : st)) : bool (= s Busy))")) 1;
    Run.eq (veq (st ^ "(fn f ((s : st)) : bool (= s (Partial 3)))")) 1;
    Run.eq (veq (st ^ "(fn f ((s : st)) : bool (<> s Open))")) 1;
    Run.eq (veq (st ^ "(fn f ((a : st) (b : st)) : bool (= a b))")) 0;
    Run.eq (veq "(type k (| Key (Other int)))\n(fn f ((k : k)) : bool (= k (Key 1)))") 0;
    Run.eq (veq "(fn f ((o : (option int))) : bool (= o (Some 1)))") 0;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/variant-eq") (Testlib.diags (st ^ "(fn f ((s : st)) : bool (= s Busy))")) with
     | [ d ] -> Run.eq d.message "equality against one constructor of `st` used as a guard: a `match` names the other constructors"
     | _ -> failwith "variant-eq message"));
  Run.register "lint_expr: tests exempt and allow" (fun () ->
    Run.eq (parse_failure "(fn f ((s : string)) : int 0)\n(test \"t\" (= (Option.value (Int.of_string? \"1\") 0) 1))") 0;
    let allowed = "(fn f ((s : string)) : int (lint-allow default-on-parse-failure \"ok\") (Option.value (Int.of_string? s) 0))" in
    Run.eq (parse_failure allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed 1);
  Run.register "lint_expr: derived excluded with all five" (fun () ->
    let src = "(type r (record (a : string) (b : int)) (derive yojson sexp show eq gen))\n(fn f ((x : r)) : int (+ (String.length (. x a)) (. x b)))" in
    Run.eq (List.length (Testlib.diags src)) 0;
    Run.eq (List.length (Testlib.diags ~strict:true src)) 0)

(* breadth of silent_drop, variant_eq, catch_discarded and vacuous_guard, with .nli imports *)
let with_nli files src =
  let d = Testlib.temp_dir "nl-lint" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

let codes_of_nli files src =
  let ds = snd (with_nli files src) in
  List.map (fun (d : Nl.Diag.t) -> d.code) (List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "lint") ds)

let init_parse_drop_breadth () =
  Run.register "lint_expr: silent_drop producers" (fun () ->
    let go dec_ty arm =
      "(fn dec ((j : int)) : " ^ dec_ty ^ " (todo \"x\"))\n"
      ^ "(fn f ((js : (list int))) : (list int) (List.filter_map (lambda ((j : int)) (match (dec j) " ^ arm ^ ")) js))"
    in
    let res = "(result int string)" and opt = "(option int)" in
    Run.eq (drop (go res "((Ok o) (Some o)) ((Error _) None)")) 1;
    Run.eq (drop (go opt "((Some o) (Some o)) (None None)")) 0;
    Run.eq (drop (go res "((Ok o) (Some o)) (_ None)")) 1;
    Run.eq (drop (go res "((Ok o) (Some o)) ((Error _) (Some 0))")) 0;
    Run.eq (drop "(fn f ((xss : (list (list int)))) : (list int) (List.filter_map (lambda ((xs : (list int))) (match (List.head? xs) ((Some o) (Some o)) (None None))) xss))") 0;
    Run.eq (drop "(fn f ((ss : (list string))) : (list int) (List.filter_map (lambda ((s : string)) (match (Int.of_string? s) ((Some o) (Some o)) (None None))) ss))") 1;
    Run.eq (strict_only "lint/silent-drop" (go res "((Ok o) (Some o)) ((Error _) None)")) (1, 1));
  Run.register "lint_expr: variant_eq breadth" (fun () ->
    let st = "(type st (| Open Busy Closed (Partial int)))\n" in
    let both src = (strict_only "lint/variant-eq" src : int * int) in
    Run.eq (both (st ^ "(fn f ((s : st)) : bool (= s Busy))")) (1, 1);
    Run.eq (both (st ^ "(fn f ((s : st)) : bool (<> s Open))")) (1, 1);
    Run.eq (both (st ^ "(fn f ((o : (option st))) : bool (= o (Some Busy)))")) (0, 0);
    (* two literal constructors compared: pinned, it fires once *)
    Run.eq (both (st ^ "(fn f ((u : unit)) : bool (= Open Busy))")) (1, 1);
    (* a prelude variant: Yojson.Safe.view has 7 constructors *)
    Run.eq (veq "(fn f ((v : Yojson.Safe.view) (s : string)) : bool (= v (Yojson.Safe.String s)))") 1;
    (* an imported .nli variant *)
    let nli = "(type color (| Red Green Blue))\n(val mk : (-> int color) (shim \"mk_color\"))\n" in
    Run.eq (codes_of_nli [ ("c.nli", nli) ] "(import C (ocaml \"c.nli\"))\n(fn f ((c : C.color)) : bool (= c C.Red))") [ "lint/variant-eq" ]);
  Run.register "lint_expr: catch_discarded breadth" (fun () ->
    let nli = "(val load? : (-> string (option int)) (shim \"int_of_string_opt\") (catch))\n(val parse! : (-> string (result int string)) (shim \"int_of_string\") (catch string))\n" in
    let imp = "(import M (ocaml \"m.nli\"))\n" in
    let go src = codes_of_nli [ ("m.nli", nli) ] (imp ^ src) in
    let want = [ "lint/catch-discarded-at-init" ] in
    Run.eq (go "(val cfg : int (Option.fold 0 (lambda ((n : int)) n) (M.load? \"x\")))") want;
    Run.eq (go "(val cfg : int (Result.value (M.parse! \"x\") 0))") want;
    Run.eq (go "(module Cfg (val v : int (Option.value (M.load? \"x\") 0)))") want;
    Run.eq (go "(val cfg : int (match (M.parse! \"x\") ((Ok n) n) ((Error _) 0)))") want;
    Run.eq (go "(val cfg : (option int) (M.load? \"x\"))") [];
    (* a typed-row value is wrapped (Env.wrapped), so its defaulted failure at init is caught too *)
    let rows = "(val get : (-> string (result int (| Not_found (Failure string)))) (shim \"M.get\") (catch Not_found Failure))\n" in
    let go_rows src = codes_of_nli [ ("m.nli", rows) ] (imp ^ src) in
    Run.eq (go_rows "(val cfg : int (Result.value (M.get \"x\") 0))") want;
    Run.eq (go_rows "(val cfg : int (match (M.get \"x\") ((Ok n) n) ((Error _) 0)))") want;
    Run.eq (go_rows "(fn f ((s : string)) : int (Result.value (M.get s) 0))") [];
    Run.eq (go "(val d : int 0)\n(val cfg : int (Option.value (M.load? \"x\") d))") [];
    Run.eq (go "(fn f ((s : string)) : int (Option.fold 0 (lambda ((n : int)) n) (M.load? s)))") []);
  Run.register "lint_expr: vacuous_guard all four" (fun () ->
    List.iter
      (fun (call, ty) ->
        Run.eq (call, vacuous ("(fn f ((x : " ^ ty ^ ")) : bool (" ^ call ^ " x \"\"))")) (call, 1))
      [ ("String.ends_with?", "string"); ("String.starts_with?", "string"); ("Req.ends-with?", "Req.text"); ("Req.starts-with?", "Req.text") ];
    Run.eq (strict_only "lint/vacuous-guard" "(fn f ((x : string)) : bool (String.ends_with? x \"\"))") (1, 1))

(* the five --strict lints (none by default) *)
let init_numeric () =
  let sc code src = (strict_only code src : int * int) in
  Run.register "lint_expr: float_eq" (fun () ->
    let c = sc "lint/float-eq" in
    Run.eq (c "(fn f ((a : float) (b : float)) : bool (= a b))") (0, 1);
    Run.eq (c "(fn f ((a : float) (b : float)) : bool (<> a b))") (0, 1);
    Run.eq (c "(fn f ((a : float) (b : float)) : bool (Float.equal a b))") (0, 1);
    Run.eq (c "(fn f ((n : int)) : bool (= n 1))") (0, 0);
    Run.eq (c "(fn f ((a : float) (b : float)) : bool (lint-allow float-eq \"x\") (= a b))") (0, 0);
    Run.eq (c "(test \"t\" (= 1.0 1.0))") (0, 0));
  Run.register "lint_expr: epsilon_compare" (fun () ->
    let c = sc "lint/epsilon-compare" in
    let f body = "(fn f ((a : float) (b : float) (eps : float)) : bool " ^ body ^ ")" in
    Run.eq (c (f "(< (Float.abs (-. a b)) 0.001)")) (0, 1);
    Run.eq (c (f "(>= 0.5 (Float.abs (-. a b)))")) (0, 1);
    Run.eq (c (f "(< (Float.abs (-. a b)) eps)")) (0, 0);
    Run.eq (c (f "(< a 0.001)")) (0, 0));
  Run.register "lint_expr: wildcard_sum_arm" (fun () ->
    let c = sc "lint/wildcard-sum-arm" in
    let t3 = "(type st (| Open Busy Closed))\n" and t2 = "(type st (| Open Busy))\n" in
    let f t body = t ^ "(fn f ((s : st)) : int " ^ body ^ ")" in
    Run.eq (c (f t3 "(match s (Open 1) (_ 2))")) (0, 1);
    Run.eq (c (f t3 "(match s (Open 1) (other 2))")) (0, 1);
    Run.eq (c (f t2 "(match s (Open 1) (_ 2))")) (0, 0);
    Run.eq (c (f t3 "(match s (_ 2))")) (0, 0);
    Run.eq (c (f t3 "(match s (Open 1) (Busy 2) (Closed 3))")) (0, 0);
    Run.eq (c "(fn f ((o : (option int))) : int (match o ((Some n) n) (_ 0)))") (0, 0);
    Run.eq (c "(fn f ((v : Yojson.Safe.view)) : int (match v ((Yojson.Safe.Int n) n) (_ 0)))") (0, 1));
  Run.register "lint_expr: sentinel_zero" (fun () ->
    let c = sc "lint/sentinel-zero" in
    let f body = "(fn f ((user-id : int) (count : int)) : bool " ^ body ^ ")" in
    Run.eq (c (f "(= user-id 0)")) (0, 1);
    Run.eq (c (f "(<> 0 user-id)")) (0, 1);
    Run.eq (c (f "(= count 0)")) (0, 0);
    Run.eq (c (f "(= user-id 1)")) (0, 0));
  Run.register "lint_expr: unused_field" (fun () ->
    let c = sc "lint/unused-field" in
    let r = "(type r (record (a : int) (b : int)) (derive yojson))\n" in
    Run.eq (c (r ^ "(fn f ((x : r)) : r {x with b 1})")) (0, 1);
    Run.eq (c (r ^ "(fn f ((x : r)) : int (match x ({a} a)))")) (0, 1);
    Run.eq (c (r ^ "(fn f ((x : r)) : int (. x a))")) (0, 1);
    Run.eq (c (r ^ "(fn f ((x : r)) : int (+ (. x a) (. x b)))")) (0, 0);
    Run.eq (c "(type r (record (a : int) (b : int)))\n(fn f ((x : r)) : int (. x a))") (0, 0);
    Run.eq (c (r ^ "(fn f ((x : r)) : int (match x ({a b} a)))")) (0, 0);
    Run.eq (c "(type r (record (a : int) (b : int)) (lint-allow unused-field \"wire\") (derive yojson))\n(fn f ((x : r)) : int (. x a))") (0, 0);
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/unused-field") (Testlib.diags ~strict:true (r ^ "(fn f ((x : r)) : int (. x a))")) with
     | [ d ] -> Run.eq (contains d.message "field `b` of `r` is decoded but never read") true
     | _ -> failwith "unused-field message"))

(* lint/float-clock, --strict only, tests exempt *)
let init_time () =
  Run.register "lint_expr: float_clock_strict" (fun () ->
    let c = strict_only "lint/float-clock" in
    Run.eq (c "(fn f ((c : Eio.clock)) : float (Eio.Time.now c))") (0, 1);
    Run.eq (c "(fn f ((c : Eio.clock)) : unit (Eio.Time.sleep c 0.5))") (0, 1);
    Run.eq (c "(fn f ((p : Eio.path)) : (option float) (Eio.Path.mtime? p))") (0, 1);
    Run.eq (c "(fn f ((p : Eio.path)) : (result float Eio.Path.fs-error) (Eio.Path.mtime p))") (0, 1);
    Run.eq (c "(fn f ((p : Eio.path)) : (result Instant.t Eio.Path.fs-error) (Eio.Path.modified p))") (0, 0);
    Run.eq (c "(fn f ((c : Eio.clock)) : Instant.t (Eio.Clock.now c))") (0, 0);
    Run.eq (c "(fn f ((c : Eio.clock)) : float (lint-allow float-clock \"legacy\") (Eio.Time.now c))") (0, 0);
    Run.eq (Nl.Driver.analyse ~strict:true ~file:"t.nl" "(fn f ((c : Eio.clock)) : float (lint-allow float-clock \"legacy\") (Eio.Time.now c))").trust.lint_allowed 1;
    Run.eq (c "(test-io \"t\" (lambda ((env : Eio.env)) (> (Eio.Time.now (Eio.Stdenv.clock env)) 0.0)))") (0, 0);
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/float-clock") (Testlib.diags ~strict:true "(fn f ((c : Eio.clock)) : float (Eio.Time.now c))") with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message "`Eio.Time.now` is float seconds; use `Eio.Clock.now` (an `Instant.t`) or `Eio.Mono.now` for elapsed time";
         Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.kind) d.fixes) [ Some "rewrite_hint" ]
     | _ -> failwith "float-clock message"))

(* lint/sql-like-param, lint/sql-write-reads; default on, tests not exempt *)
let init_sql () =
  (* a read (or write) query over a record with one string field per name *)
  let q ?(kind = `Read) ?(allow = "") names text =
    let fields = String.concat " " (List.map (fun n -> Printf.sprintf "(%s : string)" n) names) in
    let enc = String.concat " " (List.map (fun n -> Printf.sprintf "(tuple \"%s\" (Sql.of-string (. x %s)))" n n) names) in
    let ty, ctor =
      match kind with
      | `Read -> ("(Sql.query p unit Sql.read)", "Sql.read-query")
      | `Write -> ("(Sql.query p unit (Sql.write Sql.any-conflict))", "Sql.write-query")
    in
    let tail = match kind with `Read -> "Sql.no-rows" | `Write -> "Sql.no-rows Sql.any-conflict-of-sql" in
    Printf.sprintf
      "(type p (record %s))\n(fn enc ((x : p)) : (list (tuple string Sql.value)) [%s])\n(val q : %s %s(%s %S enc %s))\n"
      (if names = [] then "(z : string)" else fields)
      (if names = [] then "" else enc) ty allow ctor text tail
  in
  let n code src = List.length (List.filter (( = ) code) (lcodes src)) in
  Run.register "lint-sql: like fires" (fun () ->
    let like = n "lint/sql-like-param" in
    Run.eq (like (q [ "post" ] "select 1 from t where a like @post || '%'")) 1;
    Run.eq (like (q [ "q" ] "select 1 from t where a ilike @q")) 1;
    Run.eq (like (q [ "r" ] "select 1 from t where a similar to @r")) 1;
    Run.eq (like (q [ "s" ] "select 1 from t where a = @s")) 0;
    Run.eq (like (q [ "a"; "b" ] "select 1 from t where x like @a or y like @b")) 2;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/sql-like-param") (Testlib.diags (q [ "post" ] "select 1 from t where a like @post")) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message "`@post` is a LIKE pattern here: escape it with `Sql.escape-like` and add `escape '\\'`"
     | _ -> failwith "like message"));
  Run.register "lint-sql: like allow" (fun () ->
    let src = q ~allow:"(lint-allow sql-like-param \"escaped by the caller\") " [ "post" ] "select 1 from t where a like @post" in
    Run.eq (n "lint/sql-like-param" src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1);
  Run.register "lint-sql: write-reads" (fun () ->
    let wr = n "lint/sql-write-reads" in
    Run.eq (wr (q ~kind:`Write [] "select 1")) 1;
    Run.eq (wr (q ~kind:`Write [] "insert into t values (1)")) 0;
    Run.eq (wr (q ~kind:`Write [] "select write_audit()")) 1;
    Run.eq (wr (q ~kind:`Read [] "select 1")) 0;
    let src = q ~kind:`Write ~allow:"(lint-allow sql-write-reads \"function writes\") " [] "select write_audit()" in
    Run.eq (wr src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/sql-write-reads") (Testlib.diags (q ~kind:`Write [] "select 1")) with
     | [ d ] -> Run.eq ~show:Fun.id d.message "this write query has no insert/update/delete: a read belongs in `Sql.read-query`"
     | _ -> failwith "write-reads message"));
  Run.register "lint-sql: default on, long names, tests" (fun () ->
    (* [lcodes] already requires the same result with and without --strict *)
    Run.eq (n "lint/sql-like-param" (q [ "a" ] "select 1 where x like @a")) 1;
    let long = String.make 200 'p' in
    List.iter
      (fun (d : Nl.Diag.t) -> if d.code = "lint/sql-like-param" && String.length d.message > 160 then failwith "message over 160")
      (Testlib.diags (q [ long ] ("select 1 where x like @" ^ long)));
    (* a test with a bad query is still a bad query *)
    let tsrc =
      "(type p (record (a : string)))\n(fn enc ((x : p)) : (list (tuple string Sql.value)) [(tuple \"a\" (Sql.of-string (. x a)))])\n(test \"t\" (let ((q (Sql.read-query \"select 1 where x like @a\" enc Sql.no-rows))) true))\n"
    in
    Run.eq (n "lint/sql-like-param" tsrc) 1);
  Run.register "lint-sql: refused fixtures" (fun () ->
    List.iter
      (fun (f, code) ->
        let path = "nl/tests/unit/sql/refused-" ^ f ^ ".nl" in
        Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code (Testlib.diags_all (Run.read path))) [ code ])
      [ ("like-param", "lint/sql-like-param"); ("write-reads", "lint/sql-write-reads") ]);
  (* lint/sql-blind-write; default on, tests not exempt *)
  let blind = "lint/sql-blind-write" in
  let msg = "`exec` of a bare write discards the row count; use `Sql.exec-count`, or add `returning` and count the rows" in
  let wq t = Printf.sprintf "(Sql.write-query %S Sql.no-params Sql.no-rows Sql.any-conflict-of-sql)" t in
  let qty = "(Sql.query unit unit (Sql.write Sql.any-conflict))" in
  let go ?(verb = "Sql.exec") ?(allow = "") q =
    Printf.sprintf "(fn go ((c : (Sql.conn Sql.rw))) : unit %s(borrow c) (match (%s c %s ()) (_ ())))\n" allow verb q
  in
  let inline t = go (wq t) in
  let top t = "(val q : " ^ qty ^ " " ^ wq t ^ ")\n" ^ go "q" in
  Run.register "lint-sql: blind-write fires" (fun () ->
    Run.eq (n blind (inline "insert into t values (1)")) 1;
    Run.eq (n blind (inline "update t set a = 1 where id = 2")) 1;
    Run.eq (n blind (inline "with w as (select 1) delete from t")) 1;
    Run.eq (n blind (top "delete from t where id = 1")) 1;
    (* a same-file val in a module, named by its path *)
    Run.eq (n blind ("(module M (val q : " ^ qty ^ " " ^ wq "update t set a = 1" ^ "))\n" ^ go "M.q")) 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = blind) (Testlib.diags (inline "delete from t")) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message msg;
         if String.length d.message > 160 then failwith "message over 160 bytes"
     | _ -> failwith "blind-write message"));
  Run.register "lint-sql: blind-write silent" (fun () ->
    Run.eq (n blind (inline "insert into t values (1) returning id")) 0;
    Run.eq (n blind (top "update t set a = 1 returning a")) 0;
    Run.eq (n blind (inline "create table t (a int)")) 0;
    Run.eq (n blind (inline "call p(1)")) 0;
    Run.eq (n blind (go ~verb:"Sql.exec-count" (wq "update t set a = 1"))) 0;
    Run.eq (n blind (top "with w as (update t set a = 1 returning 1) select count(*) from w")) 0;
    (* a parameter query: the text is not visible *)
    Run.eq (n blind ("(fn go ((c : (Sql.conn Sql.rw)) (q : " ^ qty ^ ")) : unit (borrow c) (match (Sql.exec c q ()) (_ ())))\n")) 0);
  (* 10 §4: only a query of row type unit; a countable text with a hand-written decoder is silent *)
  Run.register "lint-sql: blind-write needs unit rows" (fun () ->
    let dec = "(fn dec ((r : Sql.row)) : (result int Sql.decode-error) (Ok 1))\n" in
    let dq t = Printf.sprintf "(Sql.write-query %S Sql.no-params dec Sql.any-conflict-of-sql)" t in
    let ity = "(Sql.query unit int (Sql.write Sql.any-conflict))" in
    let inline_dec = dec ^ go (dq "update t set a = 1") in
    let top_dec = dec ^ "(val q : " ^ ity ^ " " ^ dq "delete from t where id = 1" ^ ")\n" ^ go "q" in
    List.iter
      (fun src ->
        Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code (List.filter Nl.Diag.is_error (Testlib.diags src))) [];
        Run.eq (n blind src) 0)
      [ inline_dec; top_dec ];
    (* the unit-row fire cases still fire *)
    Run.eq (n blind (inline "update t set a = 1")) 1;
    Run.eq (n blind (top "delete from t where id = 1")) 1);
  (* the lint's val follow (Lint.top_lookup) and Sql_check's (visible_text) agree on the same
     sources: where exec warns, exec-count is accepted; where exec is silent on a visible text, exec-count is refused *)
  Run.register "lint-sql: blind-write agrees with sql/no-count" (fun () ->
    let hops verb t =
      "(val q1 : " ^ qty ^ " " ^ wq t ^ ")\n(val q2 : " ^ qty ^ " q1)\n(val q3 : " ^ qty ^ " q2)\n" ^ go ~verb "q3"
    in
    let param verb =
      Printf.sprintf "(fn go ((c : (Sql.conn Sql.rw)) (q : %s)) : unit (borrow c) (match (%s c q ()) (_ ())))\n" qty verb
    in
    let no_count src = List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = "sql/no-count") (Testlib.diags src)) in
    let errors src = List.map Nl.Diag.code (List.filter Nl.Diag.is_error (Testlib.diags src)) in
    List.iter
      (fun (name, mk, warns, refused) ->
        let ex = mk "Sql.exec" and ec = mk "Sql.exec-count" in
        Run.eq ~show:(fun (a, b) -> a ^ " " ^ string_of_int b) (name, n blind ex) (name, if warns then 1 else 0);
        Run.eq ~show:(fun (a, b) -> a ^ " " ^ string_of_int b) (name, no_count ec) (name, if refused then 1 else 0);
        Run.eq ~show:(fun (a, b) -> a ^ " " ^ String.concat "," b) (name, errors ex) (name, []);
        Run.eq ~show:(fun (a, b) -> a ^ " " ^ String.concat "," b) (name, errors ec) (name, if refused then [ "sql/no-count" ] else []))
      [ ("inline countable", (fun verb -> go ~verb (wq "update t set a = 1 where id = 2")), true, false);
        ("inline returning", (fun verb -> go ~verb (wq "insert into t values (1) returning id")), false, true);
        ("three hops", (fun verb -> hops verb "delete from t where id = 1"), true, false);
        ("fn parameter", param, false, false) ]);
  Run.register "lint-sql: blind-write allow, tests" (fun () ->
    let src = go ~allow:"(lint-allow sql-blind-write \"fixture\") " (wq "update t set a = 1") in
    Run.eq (n blind src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1;
    (* a test with a blind write is still a blind write *)
    let tsrc = "(test \"t\" (let ((f (lambda ((c : (Sql.conn Sql.rw))) (match (Sql.exec c " ^ wq "delete from t" ^ " ()) (_ true))))) true))\n" in
    Run.eq (n blind tsrc) 1);
  (* the twin on Mssql.exec; the literal is judged by the T-SQL lexer's tsql_counted *)
  Run.register "lint-sql: blind-write mssql" (fun () ->
    let mq ?(ctor = "write-query") t = Printf.sprintf "(Mssql.%s %S Sql.no-params [] Sql.no-rows Sql.any-conflict-of-sql)" ctor t in
    let mqty = "(Mssql.query unit unit (Sql.write Sql.any-conflict))" in
    let mgo ?(verb = "Mssql.exec") q =
      Printf.sprintf "(fn go ((c : (Mssql.conn Sql.rw))) : unit (borrow c) (match (%s c %s ()) (_ ())))\n" verb q
    in
    let mmsg = "`exec` of a bare write discards the row count; use `Mssql.exec-count`, or add `output` and count the rows" in
    Run.eq (n blind (mgo (mq "update t set a = 1 where id = 2"))) 1;
    Run.eq (n blind ("(val q : " ^ mqty ^ " " ^ mq "delete from t where id = 1" ^ ")\n" ^ mgo "q")) 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = blind) (Testlib.diags (mgo (mq "insert into t (a) values (1)"))) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message mmsg;
         if String.length d.message > 160 then failwith "message over 160 bytes"
     | _ -> failwith "mssql blind-write message");
    (* silent: an output clause, a batch the T-SQL lexer does not count, exec-count, a parameter *)
    Run.eq (n blind (mgo (mq "update t set a = 1 output inserted.id"))) 0;
    Run.eq (n blind (mgo (mq ~ctor:"batch-query" "declare @n int; update t set a = 1"))) 0;
    Run.eq (n blind (mgo ~verb:"Mssql.exec-count" (mq "update t set a = 1"))) 0;
    Run.eq (n blind ("(fn go ((c : (Mssql.conn Sql.rw)) (q : " ^ mqty ^ ")) : unit (borrow c) (match (Mssql.exec c q ()) (_ ())))\n")) 0;
    (* a batch-query whose text is one countable statement is countable *)
    Run.eq (n blind (mgo (mq ~ctor:"batch-query" "update t set a = 1"))) 1);
  (* lint/sql-status-write on the literal, both dialects; default on *)
  let status = "lint/sql-status-write" in
  let pq t = Printf.sprintf "(val q : (Sql.query unit unit (Sql.write Sql.any-conflict)) (Sql.write-query %S Sql.no-params Sql.no-rows Sql.any-conflict-of-sql))\n" t in
  let mq t = Printf.sprintf "(val q : (Mssql.query unit unit (Sql.write Sql.any-conflict)) (Mssql.write-query %S Sql.no-params [] Sql.no-rows Sql.any-conflict-of-sql))\n" t in
  let clean src = Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code (List.filter Nl.Diag.is_error (Testlib.diags src))) [] in
  Run.register "lint-sql: status-write fires" (fun () ->
    List.iter
      (fun (mk, t) ->
        clean (mk t);
        Run.eq ~show:(fun (t, k) -> t ^ " " ^ string_of_int k) (t, n status (mk t)) (t, 1))
      [ (pq, "update jobs set status = 'running' where id = 1");
        (pq, "update jobs set status = 'running'");
        (pq, "update jobs set title = 'x', status = 'finished' where id = 1 and title = 'y'");
        (pq, "update orders set order_status = 'paid' where id = 1 and status = 'x'");
        (pq, "update t set \"Status\" = 'a' where id = 1");
        (pq, "update t set (a, status) = ('x', 'y') where id = 1");
        (* the where's only mention is inside a subquery *)
        (pq, "update t set status = 'a' where id in (select id from u where status = 'b')");
        (pq, "update t set status = 'a' where exists (select 1 from u where u.status = 'b')");
        (pq, "with w as (select 1) update t set status = 'a' where id = 1 returning status");
        (mq, "update jobs set status = 'running' where id = 1");
        (mq, "update [jobs] set [status] = 'running' where [id] = 1");
        (mq, "update b set b.status = 'x' from jobs b join runs r on r.id = b.run where r.id = 4");
        (mq, "update top (10) t set job_status = 1 where id = 2");
        (* a precondition written as a case in the set list still fires: the row count is 1 either way *)
        (pq, "update jobs set status = case when status = 'waiting' then 'running' else status end where id = 1");
        (* a value's is [not] distinct from does not end the set list *)
        (pq, "update t set a = b is distinct from c, status = 'x' where id = 1");
        (pq, "update t set a = b is not distinct from c, status = 'x' where id = 1") ]);
  Run.register "lint-sql: status-write silent" (fun () ->
    List.iter
      (fun (mk, t) ->
        clean (mk t);
        Run.eq ~show:(fun (t, k) -> t ^ " " ^ string_of_int k) (t, n status (mk t)) (t, 0))
      [ (pq, "update jobs set status = 'running' where id = 1 and status = 'waiting'");
        (pq, "update jobs set status = 'running' where id = 1 and (status = 'waiting' or status = 'retry')");
        (pq, "update jobs set status = 'running' where id = 1 and status in ('waiting', 'retry')");
        (pq, "update jobs b set status = 'running' where b.id = 1 and b.status = 'waiting'");
        (pq, "update t set \"status\" = 'a' where \"status\" = 'b'");
        (pq, "update t set title = 'a' where id = 1");
        (pq, "update t set statuses = 'a' where id = 1");
        (pq, "insert into t (status) values ('a')");
        (pq, "insert into t (id, status) values (1, 'a') on conflict (id) do update set status = 'b'");
        (pq, "delete from t where id = 1");
        (pq, "update t set note = 'status = x' where id = 1");
        (mq, "update [t] set [status] = 'a' where [status] = 'b'");
        (mq, "update b set b.status = 'x' from jobs b join runs r on r.id = b.run where b.status = 'queued'");
        (* the rule is by name: another table's status in the where counts as a mention *)
        (mq, "update b set b.status = 'x' from jobs b join runs r on r.id = b.run where r.status = 'done'");
        (mq, "merge t using s on t.id = s.id when matched then update set status = 'a';") ];
    (* a parameter query: the text is not visible *)
    Run.eq (n status "(fn go ((c : (Sql.conn Sql.rw)) (q : (Sql.query unit unit (Sql.write Sql.any-conflict)))) : unit (borrow c) (match (Sql.exec-count c q ()) (_ ())))\n") 0);
  Run.register "lint-sql: status-write message, inline, allow" (fun () ->
    let msg = "`update` sets `status` with no status precondition; add `where status = …` and treat zero rows as stale" in
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = status) (Testlib.diags (pq "update jobs set status = 'running' where id = 1")) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message msg;
         if String.length d.message > 160 then failwith "message over 160 bytes"
     | _ -> failwith "status-write message");
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = status) (Testlib.diags (mq "update t set job_status = 1")) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message
           "`update` sets `job_status` with no status precondition; add `where job_status = …` and treat zero rows as stale"
     | _ -> failwith "status-write column");
    (* fn carrier: a lint-allow on the fn suppresses the inline literal inside it *)
    let fn_allowed = go ~verb:"Sql.exec-count" ~allow:"(lint-allow sql-status-write \"fixture\") " (wq "update t set status = 'a'") in
    clean fn_allowed;
    Run.eq (n status fn_allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" fn_allowed).trust.lint_allowed 1;
    (* inline at an exec-count site: one diagnostic, at the literal *)
    let inline =
      go ~verb:"Sql.exec-count" (wq "update jobs set status = 'finished' where id = 1")
    in
    Run.eq (n status inline) 1;
    (* a val used twice is one literal, one diagnostic *)
    Run.eq (n status (pq "update t set status = 'a'" ^ go ~verb:"Sql.exec-count" "q" ^ "(fn go2 ((c : (Sql.conn Sql.rw))) : unit (borrow c) (match (Sql.exec-count c q ()) (_ ())))\n")) 1;
    let allowed =
      "(val q : (Sql.query unit unit (Sql.write Sql.any-conflict)) (lint-allow sql-status-write \"fixture\") (Sql.write-query \"update t set status = 'a'\" Sql.no-params Sql.no-rows Sql.any-conflict-of-sql))\n"
    in
    clean allowed;
    Run.eq (n status allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed 1;
    (* a test is not exempt *)
    Run.eq (n status ("(test \"t\" (let ((q " ^ wq "update t set status = 'a'" ^ ")) true))\n")) 1);
  Run.register "lint-sql: status-write message clip" (fun () ->
    let one src = match List.filter (fun (d : Nl.Diag.t) -> d.code = status) (Testlib.diags src) with [ d ] -> d.message | _ -> failwith ("status-write clip: " ^ String.concat "," (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) (Testlib.diags src))) in
    (* a 62-byte column: each slot clipped to 30 bytes (27 + an ellipsis), the message at most 160 bytes *)
    let long = "a_very_long_column_name_that_ends_in_the_order_dispatch_status" in
    if String.length long < 60 then failwith "fixture shorter than 60 bytes";
    let m = one (mq ("update t set [" ^ long ^ "] = 1")) in
    if String.length m > 160 then failwith (Printf.sprintf "message %d bytes" (String.length m));
    let c = String.sub long 0 27 ^ "\xe2\x80\xa6" in
    Run.eq ~show:Fun.id m (Printf.sprintf "`update` sets `%s` with no status precondition; add `where %s = …` and treat zero rows as stale" c c);
    (* multibyte names: valid UTF-8, never a split sequence (%S writes OCaml decimal escapes, a bad escape in an nl string) *)
    let pq t =
      let b = Buffer.create (String.length t) in
      String.iter (function '"' -> Buffer.add_string b "\\\"" | '\\' -> Buffer.add_string b "\\\\" | ch -> Buffer.add_char b ch) t;
      Printf.sprintf "(val q : (Sql.query unit unit (Sql.write Sql.any-conflict)) (Sql.write-query \"%s\" Sql.no-params Sql.no-rows Sql.any-conflict-of-sql))\n" (Buffer.contents b)
    in
    List.iter
      (fun name ->
        let m = one (pq ("update t set \"" ^ name ^ "\" = 'a' where id = 1")) in
        if String.length m > 160 then failwith "multibyte message over 160 bytes";
        if not (String.is_valid_utf_8 m) then failwith ("invalid UTF-8: " ^ name))
      [ "\xc3\xa9tat_status"; String.concat "" (List.init 30 (fun _ -> "\xc3\xa9")) ^ "_status" ];
    Run.contains (one (pq "update t set \"\xc3\xa9tat_status\" = 'a' where id = 1")) "sets `\xc3\xa9tat_status` with no status precondition; add `where \xc3\xa9tat_status = ";
    Run.eq (Nl.Sql_lint_text.clip 30 (String.concat "" (List.init 30 (fun _ -> "\xc3\xa9")))) (String.concat "" (List.init 13 (fun _ -> "\xc3\xa9")) ^ "\xe2\x80\xa6"));
  Run.register "lint-sql: status-write columns" (fun () ->
    let module L = Nl.Sql_lint_text in
    let show = String.concat "," in
    Run.eq ~show (L.set_columns_of `Pg "update t set a = 1, \"B\" = 2, x.status = 3, (c, d) = (1, 2) where id = 1") [ "a"; "b"; "status"; "c"; "d" ];
    Run.eq ~show (L.set_columns_of `Mssql "update t set [a]]b] = 1, n += 2 output inserted.a where id = 1") [ "a]b"; "n" ];
    Run.eq ~show (L.where_columns_of `Pg "update t set a = 1 where id = 1 and k in (select status from u) returning status") [ "id"; "and"; "k"; "in" ];
    Run.eq ~show (L.where_columns_of `Pg "update t set a = 1") [];
    Run.eq ~show (L.set_columns_of `Pg "update t set a = b is not distinct from c, status = 'x' from u where id = 1") [ "a"; "status" ];
    (* statements split at depth-0 `;` (and GO): the update need not be first *)
    Run.eq (L.status_write `Mssql "set nocount on; update t set job_status = 1 where id = 2") (Some "job_status");
    Run.eq (L.status_write `Pg "select 1; update t set status = 'a' where status = 'b'") None;
    Run.eq (L.status_column "job-status" && L.status_column "status" && not (L.status_column "statusx")) true);
  (* An .nli query marked (countable), here the sql-gen golden of a bare update, is a blind write
     under Sql.exec; insertOrder (a write with returning, not (countable)) is not, and neither is Sql.exec-count. *)
  Run.register "lint-sql: blind-write (countable) .nli" (fun () ->
    let d = Testlib.temp_dir "nl-blind" "" in
    List.iter
      (fun f -> Out_channel.with_open_bin (Filename.concat d f) (fun oc -> output_string oc (Run.read ("nl/tests/unit/sql/gen/" ^ f))))
      [ "blogTouch.nli"; "insertOrder.nli" ];
    let src =
      "(import BlogTouch (ocaml \"blogTouch.nli\"))\n(import InsertOrder (ocaml \"insertOrder.nli\"))\n\
       (fn touch ((c : (Sql.conn Sql.rw)) (p : BlogTouch.params)) : unit (borrow c) (match (Sql.exec c BlogTouch.query p) (_ ())))\n\
       (fn order ((c : (Sql.conn Sql.rw)) (p : InsertOrder.params)) : unit (borrow c) (match (Sql.exec c InsertOrder.query p) (_ ())))\n\
       (fn counted ((c : (Sql.conn Sql.rw)) (p : BlogTouch.params)) : unit (borrow c) (match (Sql.exec-count c BlogTouch.query p) (_ ())))\n"
    in
    let ds = snd (Testlib.run ~file:(Filename.concat d "t.nl") src) in
    let errs = List.filter Nl.Diag.is_error ds in
    Run.eq ~show:(String.concat ",") (List.map (fun (x : Nl.Diag.t) -> x.code ^ " " ^ x.message) errs) [];
    let hits = List.filter (fun (x : Nl.Diag.t) -> x.code = blind) ds in
    Run.eq (List.length hits) 1;
    Run.contains (List.hd hits).message "discards the row count")

(* lint/ui-wildcard-action, lint/unkeyed-response,
   lint/ui-impure-update; default on, tests not exempt *)
let init_ui () =
  let n code src = List.length (List.filter (( = ) code) (lcodes src)) in
  let msgs code src = List.filter_map (fun (d : Nl.Diag.t) -> if d.code = code then Some d.message else None) (Testlib.diags src) in
  let ui_codes src = List.filter (fun c -> String.length c > 8 && String.sub c 0 8 = "lint/ui-") (lcodes src) in
  let tail ?(update = "~update:update") () =
    "(fn view ((w : world)) : (Ui.node msg) (Ui.text \"x\"))\n\
     (fn subs ((w : world)) : (list (Ui.sub msg)) [])\n\
     (fn program ((u : unit)) : (Ui.program world msg)\n\
    \  (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} [])) " ^ update ^ " ~view:view ~subs:subs))\n"
  in
  let world = "(type world (record (n : int)))\n" in
  let ret = "(tuple world (list (Ui.fx msg)))" in
  let upd ?(allow = "") body = Printf.sprintf "(fn update ((w : world) (m : msg)) : %s %s%s)\n" ret allow body in
  let simple = "(type msg (| Inc Dec Reset))\n" ^ world in
  let wild = "lint/ui-wildcard-action" in
  Run.register "lint-ui: wildcard fires" (fun () ->
    let src = simple ^ upd "(match m (Inc (tuple {w with n (+ (. w n) 1)} [])) (_ (tuple w [])))" ^ tail () in
    Run.eq ~show:(String.concat "|") (msgs wild src)
      [ "`update` matches `_` on `msg`: an action falls through silently; list the constructors" ];
    Run.eq (n wild src) 1;
    (* a catch-all binder is a wildcard too *)
    Run.eq (n wild (simple ^ upd "(match m (Inc (tuple w [])) (other (tuple w [])))" ^ tail ())) 1;
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = wild) (Testlib.diags src) with
     | [ d ] -> Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) [ "list the remaining constructors" ]
     | _ -> failwith "wildcard fix"));
  let auth =
    "(type auth-msg (| Login Logout Expire))\n(type msg (| Inc (Auth auth-msg)))\n" ^ world
  in
  Run.register "lint-ui: wildcard nested delegation" (fun () ->
    let src =
      auth
      ^ Printf.sprintf "(fn auth-update ((w : world) (a : auth-msg)) : %s (match a (Login (tuple w [])) (_ (tuple w []))))\n" ret
      ^ upd "(match m (Inc (tuple w [])) ((Auth a) (auth-update w a)))" ^ tail ()
    in
    Run.eq ~show:(String.concat "|") (msgs wild src)
      [ "`update` matches `_` on `auth-msg`: an action falls through silently; list the constructors" ]);
  Run.register "lint-ui: wildcard outside update" (fun () ->
    let src =
      auth
      ^ "(fn describe ((a : auth-msg)) : string (match a (Login \"in\") (_ \"other\")))\n\
         (fn main ((u : unit)) : string (describe Login))\n"
      ^ upd "(match m (Inc (tuple w [])) ((Auth a) (tuple w [])))" ^ tail ()
    in
    Run.eq (n wild src) 0);
  Run.register "lint-ui: wildcard tuple" (fun () ->
    let src = simple ^ upd "(match (tuple w m) ((tuple _ Inc) (tuple w [])) (_ (tuple w [])))" ^ tail () in
    Run.eq (n wild src) 1);
  Run.register "lint-ui: wildcard exhaustive and allow" (fun () ->
    Run.eq (n wild (simple ^ upd "(match m (Inc (tuple w [])) (Dec (tuple w [])) (Reset (tuple w [])))" ^ tail ())) 0;
    let src = simple ^ upd ~allow:"(lint-allow ui-wildcard-action \"the rest are no-ops\") " "(match m (Inc (tuple w [])) (_ (tuple w [])))" ^ tail () in
    Run.eq (n wild src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1);
  Run.register "lint-ui: wildcard message length" (fun () ->
    let long = String.make 120 'q' in
    let src =
      Printf.sprintf "(type %s (| Inc Dec Reset))\n(type msg %s)\n" long long ^ world ^ upd "(match m (Inc (tuple w [])) (_ (tuple w [])))" ^ tail ()
    in
    match msgs wild src with
    | [ m ] -> if String.length m > 160 then failwith ("message over 160: " ^ m)
    | ms -> failwith (Printf.sprintf "expected one, got %d" (List.length ms)));
  let unkeyed = "lint/unkeyed-response" in
  let resp =
    "(type msg (| (Got unit (Outcome.t Ui.response Ui.error)) (GotId int (Outcome.t Ui.response Ui.error))))\n\
     (type world (record (id : int) (s : (Ui.slot unit string)) (r : (Ui.slot int string))))\n\
     (fn on ((k : unit) (o : (Outcome.t Ui.response Ui.error))) : msg (Got k o))\n"
  in
  Run.register "lint-ui: unkeyed" (fun () ->
    let load = resp ^ "(fn a ((w : world) (u : Url.t)) : (tuple (Ui.slot unit string) (Ui.fx msg)) (Ui.load (. w s) () (Ui.request u) on))\n" in
    let fetch = resp ^ "(fn b ((u : Url.t)) : (Ui.fx msg) (Ui.fetch () (Ui.request u) on))\n" in
    let keyed =
      resp
      ^ "(fn c ((w : world) (u : Url.t)) : (tuple (Ui.slot int string) (Ui.fx msg))\n\
        \  (Ui.load (. w r) (. w id) (Ui.request u) (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (GotId k o))))\n"
    in
    Run.eq (n unkeyed load) 1;
    Run.eq (n unkeyed fetch) 1;
    Run.eq (n unkeyed keyed) 0;
    (* the key's type is unit, not only the literal *)
    let var = resp ^ "(fn b ((k : unit) (u : Url.t)) : (Ui.fx msg) (Ui.fetch k (Ui.request u) on))\n" in
    let bound = resp ^ "(fn b ((u : Url.t)) : (Ui.fx msg) (let ((k ())) (Ui.fetch k (Ui.request u) on)))\n" in
    let lvar = resp ^ "(fn a ((w : world) (k : unit) (u : Url.t)) : (tuple (Ui.slot unit string) (Ui.fx msg)) (Ui.load (. w s) k (Ui.request u) on))\n" in
    Run.eq (n unkeyed var) 1;
    Run.eq (n unkeyed bound) 1;
    Run.eq (n unkeyed lvar) 1;
    Run.eq ~show:(String.concat "|") (msgs unkeyed fetch)
      [ "key `()`: a late response cannot be told from a current one; key the request by what it depends on (an id, a range, the query)" ];
    let allowed = resp ^ "(fn b ((u : Url.t)) : (Ui.fx msg) (lint-allow unkeyed-response \"one shot\") (Ui.fetch () (Ui.request u) on))\n" in
    Run.eq (n unkeyed allowed) 0;
    (* tests are not exempt *)
    Run.eq (n unkeyed (resp ^ "(test \"t\" (match (Url.of-string? \"/x\") ((Some u) (let ((f (Ui.fetch () (Ui.request u) on))) true)) (None false)))\n")) 1);
  Run.register "lint-ui: unkeyed constant key" (fun () ->
    let o = "(o : (Outcome.t Ui.response Ui.error))" in
    let hdr =
      "(type idle (| Idle-key Busy-key))\n\
       (type msg (| (GI int (Outcome.t Ui.response Ui.error)) (GT (tuple string int) (Outcome.t Ui.response Ui.error))\n\
      \  (GK idle (Outcome.t Ui.response Ui.error)) (GS string (Outcome.t Ui.response Ui.error)) (GL (list int) (Outcome.t Ui.response Ui.error)) (GO (option int) (Outcome.t Ui.response Ui.error))))\n\
       (type wu (record (url : Url.t) (id : int) (si : (Ui.slot int string)) (st : (Ui.slot (tuple string int) string))\n\
      \  (sl : (Ui.slot (list int) string)) (sk : (Ui.slot idle string)) (so : (Ui.slot (option int) string))))\n"
    in
    let mk ?(extra = "") ?(pre = "") ?(slot = "si") ?(kt = "int") ?(ctor = "GI") ?(key = "1") ?(req = "(Ui.request (. w url))") ?(wrap = fun x -> x) () =
      hdr ^ pre
      ^ Printf.sprintf "(fn a ((w : wu)%s) : (tuple (Ui.slot %s string) (Ui.fx msg)) %s)\n" extra kt
          (wrap (Printf.sprintf "(Ui.load (. w %s) %s %s (lambda ((k : %s) %s) (%s k o)))" slot key req kt o ctor))
    in
    (* the zero cases must typecheck: no error diagnostics anywhere *)
    let n unkeyed src =
      let errs = List.filter (fun (d : Nl.Diag.t) -> d.severity = Nl.Diag.Error) (Testlib.diags src) in
      Run.eq ~show:(fun l -> String.concat "|" (List.map (fun (d : Nl.Diag.t) -> d.message) l)) errs [];
      n unkeyed src
    in
    let n1 ?extra ?pre ?slot ?kt ?ctor ?key ?req ?wrap () = n unkeyed (mk ?extra ?pre ?slot ?kt ?ctor ?key ?req ?wrap ()) in
    Run.eq ~show:string_of_int (n1 ()) 1;
    Run.eq ~show:string_of_int (n1 ~slot:"st" ~kt:"(tuple string int)" ~ctor:"GT" ~key:"(tuple \"x\" 0)" ()) 1;
    Run.eq ~show:string_of_int (n1 ~slot:"sk" ~kt:"idle" ~ctor:"GK" ~key:"Idle-key" ()) 1;
    Run.eq ~show:string_of_int (n1 ~slot:"so" ~kt:"(option int)" ~ctor:"GO" ~key:"(Some 3)" ()) 1;
    Run.eq ~show:string_of_int (n1 ~key:"(. w id)" ()) 0;
    let via scrut x = "(match " ^ scrut ^ " ((Some u) " ^ x ^ ") (None (tuple (. w si) (Ui.log \"x\"))))" in
    Run.eq ~show:string_of_int (n1 ~req:"(Ui.request u)" ~wrap:(via "(Url.of-string? \"/fixed\")") ()) 0;
    Run.eq ~show:string_of_int (n1 ~pre:"(val path : string \"/x\")\n" ~req:"(Ui.request u)" ~wrap:(via "(Url.of-string? path)") ()) 0;
    Run.eq ~show:string_of_int (n1 ~req:"(Ui.request u)" ~wrap:(via "(Url.of-string? (Url.to-string (. w url)))") ()) 1;
    Run.eq ~show:string_of_int (n1 ~key:"k" ~wrap:(fun x -> "(let ((k 1)) " ^ x ^ ")") ()) 1;
    Run.eq ~show:string_of_int (n1 ~slot:"sl" ~kt:"(list int)" ~ctor:"GL" ~key:"[1 2]" ()) 1;
    (* a constant key through a match arm *)
    Run.eq ~show:string_of_int (n1 ~key:"k" ~wrap:(fun x -> "(match (Some 1) ((Some k) " ^ x ^ ") (None (tuple (. w si) (Ui.log \"x\"))))") ()) 1;
    (* a same-named let elsewhere does not make a lambda parameter constant, nor a constant url a varying one *)
    let sib key req param ptype lett =
      hdr ^ Printf.sprintf "(fn a ((w : wu)) : (tuple %s (-> %s (tuple (Ui.slot int string) (Ui.fx msg)))) (tuple %s (lambda ((%s : %s)) (Ui.load (. w si) %s %s (lambda ((k : int) %s) (GI k o))))))\n"
        (if lett = "" then "int" else "(option Url.t)") ptype (if lett = "" then "1" else lett) param ptype key req o
    in
    Run.eq ~show:string_of_int (n unkeyed (sib "k" "(Ui.request (. w url))" "k" "int" "")) 0;
    Run.eq ~show:string_of_int (n unkeyed (sib "1" "(Ui.request (. w url))" "k" "int" "")) 1;
    (* a constant key and a request through a lambda param u, while a let u elsewhere is a constant url *)
    Run.eq ~show:string_of_int (n unkeyed (sib "1" "(Ui.request u)" "u" "Url.t" "(let ((u (Url.of-string? \"/a\"))) u)")) 1;
    (* a request from a global ref varies *)
    Run.eq ~show:string_of_int
      (n1 ~pre:"(val cur : (ref (option Url.t)) (ref (Url.of-string? \"/a\")))\n" ~req:"(Ui.request u)" ~wrap:(via "(deref cur)") ()) 1;
    (* a val applying a fn to constants is constant; one reading a ref is not *)
    let mkf = "(fn mk ((s : string)) : (option Url.t) (Url.of-string? s))\n" in
    Run.eq ~show:string_of_int (n1 ~pre:(mkf ^ "(val home : (option Url.t) (mk \"/x\"))\n") ~req:"(Ui.request u)" ~wrap:(via "home") ()) 0;
    Run.eq ~show:string_of_int (n1 ~pre:"(val home : (option Url.t) (Url.of-string? \"/x\"))\n" ~req:"(Ui.request u)" ~wrap:(via "home") ()) 0;
    Run.eq ~show:string_of_int (n1 ~pre:"(val cur : (ref (option Url.t)) (ref None))\n" ~req:"(Ui.request u)" ~wrap:(via "(deref cur)") ()) 1;
    Run.eq ~show:string_of_int
      (n1 ~pre:(mkf ^ "(val cs : (ref string) (ref \"/x\"))\n(val home : (option Url.t) (mk (deref cs)))\n") ~req:"(Ui.request u)" ~wrap:(via "home") ()) 1;
    (* a binding means what it meant where it was made, whatever shadows its name later *)
    Run.eq ~show:string_of_int (n1 ~extra:" (id : int)" ~key:"k" ~wrap:(fun x -> "(let ((k id)) (let ((id 1)) " ^ x ^ "))") ()) 0;
    Run.eq ~show:string_of_int
      (n1 ~extra:" (uu : (option Url.t))" ~req:"(Ui.request u)"
         ~wrap:(fun x -> "(let ((v uu)) (let ((uu (Url.of-string? \"/a\"))) " ^ via "v" x ^ "))") ())
      1;
    (* a pure prelude value that makes a mutable array is not constant *)
    Run.eq ~show:string_of_int
      (n1 ~pre:"(val xs : (array Url.t) (Array.of_list []))\n" ~req:"(Ui.request u)" ~wrap:(via "(Array.get? xs 0)") ()) 1;
    (* depth exhaustion: a chain of five lets to a constant request is unknown, silent *)
    Run.eq ~show:string_of_int
      (n1 ~req:"(Ui.request u)"
         ~wrap:(fun x ->
           "(let ((p0 \"/x\")) (let ((p1 p0)) (let ((p2 p1)) (let ((p3 p2)) (let ((p4 p3)) (match (Url.of-string? p4) ((Some u) " ^ x
           ^ ") (None (tuple (. w si) (Ui.log \"x\")))))))))")
         ())
      0;
    (* a tuple pattern over a syntactic tuple binds each name to its own component *)
    Run.eq ~show:string_of_int
      (n1 ~pre:"(val home : (option Url.t) (Url.of-string? \"/save\"))\n" ~req:"r"
         ~wrap:(fun x -> via "home" ("(let (((tuple r k) (tuple (Ui.request u) (. w id)))) " ^ x ^ ")")) ())
      0;
    Run.eq ~show:string_of_int (n1 ~key:"k" ~req:"r" ~wrap:(fun x -> "(let (((tuple r k) (tuple (Ui.request (. w url)) 1))) " ^ x ^ ")") ()) 1;
    Run.eq ~show:string_of_int (n1 ~pre:"(val kk : int 1)\n" ~key:"kk" ()) 1;
    Run.eq ~show:string_of_int (n1 ~wrap:(fun x -> "(lint-allow unkeyed-response \"one\") " ^ x) ()) 0;
    Run.eq ~show:(String.concat "|") (msgs unkeyed (mk ()))
      [ "key `1` is a constant: a late response cannot be told from a current one; key the request by what it depends on (an id, a range, the query)" ];
    List.iter (fun m -> Run.eq (String.length m <= 160) true)
      (msgs unkeyed (mk ~slot:"st" ~kt:"(tuple string int)" ~ctor:"GT" ~key:"(tuple \"a-long-constant-key-text\" 0)" ()));
    let fetch = hdr ^ "(fn b ((u : Url.t)) : (Ui.fx msg) (Ui.fetch \"cfg\" (Ui.request u) (lambda ((k : string) " ^ o ^ ") (GS k o))))\n" in
    Run.eq ~show:string_of_int (n unkeyed fetch) 0);
  (* lint/unkeyed-write *)
  Run.register "lint-ui: unkeyed write" (fun () ->
    let uw = "lint/unkeyed-write" in
    let o = "(o : (Outcome.t Ui.response Ui.error))" in
    let hdr =
      "(type msg (| (GI int (Outcome.t Ui.response Ui.error))))\n\
       (type wu (record (url : Url.t) (id : int) (si : (Ui.slot int string))))\n"
    in
    let at ?(pre = "") ?(fetch = false) ?(wrap = fun x -> x) ?(params = "") req =
      hdr ^ pre
      ^
      if fetch then
        Printf.sprintf "(fn a ((w : wu)%s) : (Ui.fx msg) %s)\n" params
          (wrap (Printf.sprintf "(Ui.fetch (. w id) %s (lambda ((k : int) %s) (GI k o)))" req o))
      else
        Printf.sprintf "(fn a ((w : wu)%s) : (tuple (Ui.slot int string) (Ui.fx msg)) %s)\n" params
          (wrap (Printf.sprintf "(Ui.load (. w si) (. w id) %s (lambda ((k : int) %s) (GI k o)))" req o))
    in
    (* every case must typecheck: no error diagnostics anywhere *)
    let n src =
      let errs = List.filter (fun (d : Nl.Diag.t) -> d.severity = Nl.Diag.Error) (Testlib.diags src) in
      Run.eq ~show:(fun l -> String.concat "|" (List.map (fun (d : Nl.Diag.t) -> d.message) l)) errs [];
      n uw src
    in
    let meth m = Printf.sprintf "(Ui.with-method Ui.%s (Ui.request (. w url)))" m in
    let msg m site =
      Printf.sprintf
        "`%s` through `%s` without an `Idempotency-Key` header: a retried request repeats the write; add `(Ui.with-header \"Idempotency-Key\" key r)`"
        m site
    in
    Run.eq ~show:(String.concat "|") (msgs uw (at (meth "Post"))) [ msg "Post" "Ui.load" ];
    Run.eq ~show:string_of_int (n (at (meth "Post"))) 1;
    List.iter
      (fun m ->
        Run.eq ~show:(String.concat "|") (msgs uw (at (meth m))) [ msg m "Ui.load" ];
        Run.eq ~show:string_of_int (n (at (meth m))) 1)
      [ "Put"; "Patch"; "Delete" ];
    Run.eq ~show:string_of_int (n (at (meth "Get"))) 0;
    Run.eq ~show:string_of_int (n (at "(Ui.request (. w url))")) 0;
    (* the header, case-insensitively, silences it; another header does not *)
    Run.eq ~show:string_of_int (n (at ("(Ui.with-header \"idempotency-key\" \"k1\" " ^ meth "Post" ^ ")"))) 0;
    Run.eq ~show:string_of_int (n (at ("(Ui.with-header \"Idempotency-Key\" \"k1\" " ^ meth "Post" ^ ")"))) 0;
    Run.eq ~show:string_of_int (n (at ("(Ui.with-header \"Accept\" \"text/plain\" " ^ meth "Post" ^ ")"))) 1;
    (* a header name that is not a literal is unknown: silent *)
    Run.eq ~show:string_of_int (n (at ~params:" (h : string)" ("(Ui.with-header h \"k1\" " ^ meth "Post" ^ ")"))) 0;
    (* with-body and with-timeout-ms pass through, on either side of the method *)
    Run.eq ~show:string_of_int (n (at ("(Ui.with-timeout-ms 500 (Ui.with-body \"x\" " ^ meth "Post" ^ "))"))) 1;
    Run.eq ~show:string_of_int
      (n (at "(Ui.with-method Ui.Post (Ui.with-body \"x\" (Ui.with-header \"Idempotency-Key\" \"k\" (Ui.request (. w url)))))")) 0;
    (* a let-bound request is followed *)
    Run.eq ~show:string_of_int (n (at ~wrap:(fun x -> "(let ((r " ^ meth "Patch" ^ ")) " ^ x ^ ")") "r")) 1;
    (* fetch sites too *)
    Run.eq ~show:(String.concat "|") (msgs uw (at ~fetch:true (meth "Delete"))) [ msg "Delete" "Ui.fetch" ];
    Run.eq ~show:string_of_int (n (at ~fetch:true (meth "Post"))) 1;
    Run.eq ~show:string_of_int (n (at ~fetch:true (meth "Get"))) 0;
    (* one level into a top-level fn of this file, its parameters as unknown leaves *)
    let mk = "(fn mk ((u : Url.t)) : Ui.request (Ui.with-method Ui.Post (Ui.request u)))\n" in
    Run.eq ~show:string_of_int (n (at ~pre:mk "(mk (. w url))")) 1;
    let mkh = "(fn mk ((u : Url.t) (k : string)) : Ui.request (Ui.with-header \"Idempotency-Key\" k (Ui.with-method Ui.Post (Ui.request u))))\n" in
    Run.eq ~show:string_of_int (n (at ~pre:mkh "(mk (. w url) \"k\")")) 0;
    (* a header added outside an inlined helper that sets Post *)
    Run.eq ~show:string_of_int (n (at ~pre:mk "(Ui.with-header \"Idempotency-Key\" \"k\" (mk (. w url)))")) 0;
    (* the outer method wins *)
    Run.eq ~show:string_of_int (n (at ("(Ui.with-method Ui.Get " ^ meth "Post" ^ ")"))) 0;
    Run.eq ~show:string_of_int (n (at ("(Ui.with-method Ui.Post " ^ meth "Get" ^ ")"))) 1;
    (* a method taken from a parameter is unknown *)
    let mkm = "(fn mk ((u : Url.t) (m : Ui.method)) : Ui.request (Ui.with-method m (Ui.request u)))\n" in
    Run.eq ~show:string_of_int (n (at ~pre:mkm "(mk (. w url) Ui.Post)")) 0;
    (* no deeper than one level *)
    let deep = mk ^ "(fn mk2 ((u : Url.t)) : Ui.request (mk u))\n" in
    Run.eq ~show:string_of_int (n (at ~pre:deep "(mk2 (. w url))")) 0;
    (* a request from a fn parameter is unknown *)
    Run.eq ~show:string_of_int (n (at ~params:" (r : Ui.request)" "r")) 0;
    Run.eq ~show:string_of_int (n (at ~params:" (r : Ui.request)" "(Ui.with-body \"x\" r)")) 0;
    (* lint-allow *)
    let allowed = at ~wrap:(fun x -> "(lint-allow unkeyed-write \"the server dedupes by body\") " ^ x) (meth "Post") in
    Run.eq ~show:string_of_int (n allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed 1;
    List.iter (fun m -> if String.length m > 160 then failwith ("message over 160: " ^ m))
      (msgs uw (at ~fetch:true (meth "Delete")) @ msgs uw (at (meth "Delete")));
    (* tests are not exempt *)
    Run.eq ~show:string_of_int
      (n (hdr ^ "(test \"t\" (match (Url.of-string? \"/x\") ((Some u) (let ((f (Ui.fetch 1 (Ui.with-method Ui.Put (Ui.request u)) (lambda ((k : int) " ^ o ^ ") (GI k o))))) true)) (None false)))\n"))
      1);
  (* lint/duration-compare *)
  Run.register "lint-time: duration compare" (fun () ->
    let dc = "lint/duration-compare" in
    let f body = "(fn f ((d : Duration.t) (e : Duration.t)) : bool " ^ body ^ ")\n" in
    Run.eq ~show:string_of_int (n dc (f "(< (Duration.to-ms d) 3600000)")) 1;
    Run.eq ~show:string_of_int (n dc (f "(>= 10 (Duration.to-seconds d))")) 1;
    Run.eq ~show:string_of_int (n dc (f "(= (Duration.to-ms d) 0)")) 1;
    Run.eq ~show:string_of_int (n dc (f "(<> (Duration.to-seconds d) 0)")) 1;
    Run.eq ~show:string_of_int (n dc (f "(Duration.shorter? d e)")) 0;
    Run.eq ~show:string_of_int (n dc (f "(< (+ (Duration.to-ms d) 1) 5)")) 0;
    Run.eq ~show:string_of_int (n dc "(fn f ((d : Duration.t)) : int (+ (Duration.to-ms d) 1))\n") 0;
    let allowed = "(fn f ((d : Duration.t)) : bool (lint-allow duration-compare \"short spans only\") (< (Duration.to-ms d) 5))\n" in
    Run.eq ~show:string_of_int (n dc allowed) 0;
    Run.eq ((Nl.Driver.analyse ~file:"t.nl" allowed).trust.lint_allowed) 1;
    Run.eq ~show:string_of_int (n dc (f "(let ((s (Duration.to-seconds d))) (< s 10))")) 1;
    Run.eq ~show:string_of_int (n dc (f "(let ((s (+ (Duration.to-ms d) 1))) (< s 10))")) 0;
    Run.eq ~show:string_of_int (n dc "(fn f ((s : int)) : bool (< s 10))\n") 0;
    Run.eq ~show:string_of_int (n dc "(test \"t\" (< (Duration.to-ms (Duration.of-ms 1)) 5))\n") 1;
    let m1 = msgs dc (f "(< (Duration.to-ms d) 3600000)") and m2 = msgs dc (f "(>= 10 (Duration.to-seconds d))") in
    Run.eq ~show:string_of_int (List.length m1 + List.length m2) 2;
    List.iter (fun m -> if String.length m > 160 then failwith ("message over 160: " ^ m)) (m1 @ m2);
    let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false in
    Run.eq (List.hd m1) "comparing `Duration.to-ms` with a number wraps at 2^31 ms under melange and ignores sign; use `Duration.shorter?` or `Instant.within?`";
    Run.eq (List.hd m2) "comparing `Duration.to-seconds` with a number wraps after about 68 years under melange and ignores sign; use `Duration.shorter?` or `Instant.within?`";
    ignore has;
    (match msgs dc (f "(let ((s (Duration.to-seconds d))) (< s 10))") with
     | [ m ] -> Run.eq (has m "68 years") true
     | _ -> failwith "expected one message"));
  (* a file with no Duration.to-ms/to-seconds pays nothing per comparison, and
     one that has a single use still finds it *)
  Run.register "lint-time: duration compare size" (fun () ->
    let dc = "lint/duration-compare" in
    let gen ?(odd = -1) k =
      String.concat ""
        (List.init k (fun i ->
             if i = odd then Printf.sprintf "(fn f%d ((d : Duration.t)) : bool (let ((y (Duration.to-ms d))) (< y 10)))\n" i
             else Printf.sprintf "(fn f%d ((x : int)) : bool (let ((y (+ x 1))) (< y 10)))\n" i))
    in
    let src = gen 500 in
    let t0 = Unix.gettimeofday () in
    let ds = Testlib.diags src in
    let dt = Unix.gettimeofday () -. t0 in
    if dt > 3.0 then failwith (Printf.sprintf "500 fns checked in %.2f s (bound 3 s)" dt);
    Run.eq ~show:string_of_int (List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = dc) ds)) 0;
    Run.eq ~show:string_of_int (n dc (gen ~odd:250 500)) 1;
    (* a top-level val applying to-ms turns on only the roots that name it *)
    let lim = "(val limit-ms : int (Duration.to-ms (Duration.of-minutes 60)))\n" in
    let src = lim ^ gen 500 in
    let t0 = Unix.gettimeofday () in
    let ds = Testlib.diags src in
    let dt = Unix.gettimeofday () -. t0 in
    if dt > 3.0 then failwith (Printf.sprintf "500 fns and a to-ms val checked in %.2f s (bound 3 s)" dt);
    Run.eq ~show:string_of_int (List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = dc) ds)) 0;
    Run.eq ~show:string_of_int (n dc (lim ^ gen 500 ^ "(fn g ((x : int)) : bool (< x limit-ms))\n")) 1);
  let impure = "lint/ui-impure-update" in
  let imp_src =
    "(type msg (| Inc Dec))\n" ^ world
    ^ "(val cache : (Hashtbl.t string int) (Hashtbl.create 16))\n\
       (val hits : (ref int) (ref 0))\n\
       (fn bump ((w : world)) : world {w with n (+ (. w n) (deref hits))})\n"
    ^ upd
        "(match m (Inc (let ((t (Hashtbl.create 4))) (do (Hashtbl.replace t \"a\" 1) (tuple (bump w) [])))) (Dec (tuple w [])))"
    ^ "(fn view ((w : world)) : (Ui.node msg) (Ui.text (Int.to_string (+ (Option.value (Hashtbl.find? cache \"k\") 0) (Hashtbl.length cache)))))\n\
       (fn subs ((w : world)) : (list (Ui.sub msg)) (do (prerr_endline \"x\") []))\n\
       (fn init ((u : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n (Hashtbl.length cache)} []))\n\
       (fn program ((u : unit)) : (Ui.program world msg) (Ui.make ~init:init ~update:update ~view:view ~subs:subs))\n"
  in
  Run.register "lint-ui: impure" (fun () ->
    Run.eq ~show:(String.concat "|") (List.sort compare (msgs impure imp_src))
      [ "`subs` calls the ambient `prerr_endline`: perform IO through a `Ui.fx` effect";
        "`update` reaches the global mutable `hits`: keep the state in the world";
        "`view` reaches the global mutable `cache`: keep the state in the world" ];
    Run.eq (n impure imp_src) 3;
    (* outside a Ui program the same reads are not linted *)
    let plain =
      "(val hits : (ref int) (ref 0))\n(fn bump ((k : int)) : int (+ k (deref hits)))\n(fn shout ((u : unit)) : unit (prerr_endline \"x\"))\n"
    in
    Run.eq (n impure plain) 0);
  Run.register "lint-ui: impure allow" (fun () ->
    let src =
      "(type msg (| Inc))\n" ^ world
      ^ "(val hits : (ref int) (ref 0))\n"
      ^ upd ~allow:"(lint-allow ui-impure-update \"a debug counter\") " "(tuple {w with n (deref hits)} [])" ^ tail ()
    in
    Run.eq (n impure src) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1);
  Run.register "lint-ui: impure message length" (fun () ->
    let long = String.make 150 'h' in
    let src = "(type msg (| Inc))\n" ^ world ^ Printf.sprintf "(val %s : (ref int) (ref 0))\n" long ^ upd (Printf.sprintf "(tuple {w with n (deref %s)} [])" long) ^ tail () in
    match msgs impure src with
    | [ m ] -> if String.length m > 160 then failwith ("message over 160: " ^ m)
    | ms -> failwith (Printf.sprintf "expected one, got %d" (List.length ms)));
  Run.register "lint-ui: partial-application root" (fun () ->
    let pre =
      "(type msg (| Inc Dec))\n" ^ world
      ^ "(type cfg (record (k : int)))\n\
         (val hits : (ref int) (ref 0))\n"
      ^ Printf.sprintf "(fn update-with ((c : cfg) (w : world) (m : msg)) : %s (match m (Inc (tuple {w with n (deref hits)} [])) (_ (tuple w []))))\n" ret
      ^ "(fn view ((w : world)) : (Ui.node msg) (Ui.text \"x\"))\n\
         (fn subs ((w : world)) : (list (Ui.sub msg)) [])\n"
    in
    let partial =
      pre
      ^ "(fn program ((c : cfg)) : (Ui.program world msg)\n\
        \  (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} [])) ~update:(update-with c) ~view:view ~subs:subs))\n"
    in
    Run.eq ~show:(String.concat ",") (List.sort compare (ui_codes partial)) [ impure; wild ];
    let bound =
      pre
      ^ "(fn program ((c : cfg)) : (Ui.program world msg)\n\
        \  (let ((u (update-with c))) (Ui.make ~init:(lambda ((x : unit)) (tuple {n 0} [])) ~update:u ~view:view ~subs:subs)))\n"
    in
    (* a let-bound root is opaque to the lints, and says so *)
    Run.eq ~show:(String.concat ",") (ui_codes bound) [ "lint/ui-update-root" ]);
  Run.register "lint-ui: lambda root" (fun () ->
    let src =
      simple
      ^ "(fn view ((w : world)) : (Ui.node msg) (Ui.text \"x\"))\n\
         (fn program ((u : unit)) : (Ui.program world msg)\n\
        \  (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} []))\n\
        \    ~update:(lambda ((w : world) (m : msg)) (match m (Inc (tuple w [])) (_ (tuple w []))))\n\
        \    ~view:view ~subs:(lambda ((w : world)) (do (prerr_endline \"s\") []))))\n"
    in
    Run.eq ~show:(String.concat ",") (List.sort compare (ui_codes src)) [ impure; wild ]);
  (* the update-purity cases over a counter program *)
  let common =
    "(type msg (| Inc Dec Reset))\n(type world (record (n : int)))\n\
     (fn init ((_ : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n 0} []))\n\
     (fn view ((w : world)) : (Ui.node msg) (Ui.text (Int.to_string (. w n))))\n\
     (fn subs ((_ : world)) : (list (Ui.sub msg)) [])\n"
  in
  let uroot = "lint/ui-update-root" in
  let wild_upd = "(lambda ((w : world) (m : msg)) (match m (Inc (tuple {w with n (+ (. w n) 1)} [])) (_ (tuple w []))))" in
  let prog body = "(fn program ((_ : unit)) : (Ui.program world msg)\n  " ^ body ^ ")\n" in
  let via_wrapper =
    common
    ^ "(fn wrap ((f : (-> world msg (tuple world (list (Ui.fx msg))))) (w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (f w m))\n"
    ^ prog ("(Ui.make ~init:init ~update:(wrap " ^ wild_upd ^ ") ~view:view ~subs:subs)")
  in
  let via_local = common ^ prog ("(let ((upd " ^ wild_upd ^ ")) (Ui.make ~init:init ~update:upd ~view:view ~subs:subs))") in
  let via_param =
    common
    ^ "(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))\n\
      \  (match m (Inc (tuple {w with n (+ (. w n) 1)} [])) (_ (tuple w []))))\n\
       (fn mk ((u : (-> world msg (tuple world (list (Ui.fx msg)))))) : (Ui.program world msg)\n\
      \  (Ui.make ~init:init ~update:u ~view:view ~subs:subs))\n\
       (fn program ((_ : unit)) : (Ui.program world msg) (mk update))\n"
  in
  Run.register "lint-ui: update-root" (fun () ->
    List.iter (fun src -> Run.eq ~show:(String.concat ",") (List.filter (( = ) uroot) (lcodes src)) [ uroot ]) [ via_wrapper; via_local; via_param ];
    Run.eq ~show:(String.concat "|") (msgs uroot via_local)
      [ "`~update` is not a top-level function or a lambda, so the UI lints cannot see it; bind it at top level" ];
    (* a view passed through a local is reported in its own role *)
    let both = common ^ prog "(let ((v view)) (Ui.make ~init:init ~update:(lambda ((w : world) (m : msg)) (tuple w [])) ~view:v ~subs:subs))" in
    Run.eq ~show:(String.concat "|") (msgs uroot both)
      [ "`~view` is not a top-level function or a lambda, so the UI lints cannot see it; bind it at top level" ];
    (* clean: names, lambdas, a partial of a top-level fn passed a top-level fn *)
    let clean =
      common
      ^ "(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (match m (Inc (tuple w [])) (Dec (tuple w [])) (Reset (tuple w []))))\n\
         (fn wrap ((f : (-> world msg (tuple world (list (Ui.fx msg))))) (w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (f w m))\n"
      ^ prog "(Ui.make ~init:init ~update:(wrap update) ~view:(lambda ((w : world)) (view w)) ~subs:subs)"
    in
    Run.eq ~show:(String.concat ",") (ui_codes clean) [];
    (* the partial's top-level fn argument is reached: its wildcard is linted *)
    let reached =
      common
      ^ "(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (match m (Inc (tuple w [])) (_ (tuple w []))))\n\
         (fn wrap ((f : (-> world msg (tuple world (list (Ui.fx msg))))) (w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (f w m))\n"
      ^ prog "(Ui.make ~init:init ~update:(wrap update) ~view:view ~subs:subs)"
    in
    Run.eq ~show:(String.concat ",") (ui_codes reached) [ wild ];
    let allowed =
      common
      ^ "(fn mk ((u : (-> world msg (tuple world (list (Ui.fx msg)))))) : (Ui.program world msg) (lint-allow ui-update-root \"a builder\")\n\
        \  (Ui.make ~init:init ~update:u ~view:view ~subs:subs))\n"
    in
    Run.eq (n uroot allowed) 0;
    Run.eq (List.length (List.filter (( = ) uroot) (lint_codes ~strict:false via_local))) 1);
  Run.register "lint-ui: captures" (fun () ->
    let view_env =
      "(type msg (| Inc))\n(type world (record (n : int)))\n\
       (fn init ((_ : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n 0} []))\n\
       (fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (match m (Inc (tuple {w with n (+ (. w n) 1)} []))))\n\
       (fn subs ((_ : world)) : (list (Ui.sub msg)) [])\n\
       (fn main ((env : Eio.env)) : unit\n\
      \  (let ((t0 (Ui.Test.start (Ui.make ~init:init ~update:update\n\
      \               ~view:(lambda ((w : world)) (do (Eio.Flow.copy_string \"IO from view\\n\" (Eio.Stdenv.stdout env)) (Ui.text \"x\")))\n\
      \               ~subs:subs))))\n\
      \    (let ((t1 (Ui.Test.send t0 Inc))) (Ui.Test.stop t1))))\n"
    in
    Run.eq ~show:(String.concat "|") (msgs impure view_env)
      [ "`view` captures `env` : Eio.env, so it can do IO outside the runtime; pass what it needs through the world or an effect" ];
    let update_ref =
      "(type msg (| Inc))\n(type world (record (n : int)))\n\
       (fn init ((_ : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n 0} []))\n\
       (fn subs ((_ : world)) : (list (Ui.sub msg)) [])\n"
      ^ prog
          "(let ((hits (ref 0)))\n\
          \    (Ui.make ~init:init\n\
          \      ~update:(lambda ((w : world) (m : msg)) (match m (Inc (do (set! hits (+ (deref hits) 1)) (tuple w [])))))\n\
          \      ~view:(lambda ((w : world)) (Ui.text (Int.to_string (deref hits))))\n\
          \      ~subs:subs))"
    in
    Run.eq ~show:(String.concat "|") (msgs impure update_ref)
      [ "`update` captures `hits` : (ref int), so it can do IO outside the runtime; pass what it needs through the world or an effect" ];
    let partial_ref =
      common
      ^ "(val hits : (ref int) (ref 0))\n\
         (fn update-with ((r : (ref int)) (w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))\n\
        \  (match m (Inc (tuple {w with n (deref r)} [])) (Dec (tuple w [])) (Reset (tuple w []))))\n"
      ^ prog "(Ui.make ~init:init ~update:(update-with hits) ~view:view ~subs:subs)"
    in
    Run.eq ~show:(String.concat "|") (msgs impure partial_ref)
      [ "`update` captures `hits` : (ref int), so it can do IO outside the runtime; pass what it needs through the world or an effect" ];
    (* an immutable capture is fine *)
    let pure =
      common
      ^ prog
          "(let ((step 2) (names [\"a\"]))\n\
          \    (Ui.make ~init:init ~update:(lambda ((w : world) (m : msg)) (tuple {w with n (+ (. w n) step)} []))\n\
          \      ~view:(lambda ((w : world)) (Ui.text (String.concat \",\" names))) ~subs:subs))"
    in
    Run.eq ~show:(String.concat ",") (ui_codes pure) [];
    (* an imported .nli mutable read inside update *)
    let nli_mutable =
      common
      ^ "(import Store (ocaml \"store.nli\"))\n\
         (fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))\n\
        \  (match m (Inc (do (Store.bump ()) (tuple {w with n (deref Store.hits)} []))) (Dec (tuple w [])) (Reset (tuple w []))))\n"
      ^ prog "(Ui.make ~init:init ~update:update ~view:view ~subs:subs)"
    in
    let ds = snd (with_nli [ ("store.nli", "(val hits : (ref int))\n(val bump : (-> unit unit))\n") ] nli_mutable) in
    Run.eq ~show:(String.concat "|")
      (List.filter_map (fun (d : Nl.Diag.t) -> if d.code = impure then Some d.message else None) ds)
      [ "`update` reaches the global mutable `Store.hits`: keep the state in the world" ];
    let long = String.make 150 'h' in
    let src = Str.global_replace (Str.regexp_string "hits") long update_ref in
    match msgs impure src with
    | [ m ] -> if String.length m > 160 then failwith ("message over 160: " ^ m)
    | ms -> failwith (Printf.sprintf "expected one, got %d" (List.length ms)));
  Run.register "lint-ui: default on" (fun () ->
    (* [lcodes] requires the same codes with and without --strict; these fire without it *)
    let src = simple ^ upd "(match m (Inc (tuple w [])) (_ (tuple w [])))" ^ tail () in
    Run.eq (List.length (List.filter (( = ) wild) (lint_codes ~strict:false src))) 1;
    Run.eq (List.length (List.filter (( = ) impure) (lint_codes ~strict:false imp_src))) 3);
  Run.register "lint-ui: refused fixtures" (fun () ->
    List.iter
      (fun (f, code) ->
        let path = "nl/tests/unit/ui/refused-" ^ f ^ ".nl" in
        Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code (Testlib.diags_all (Run.read path))) [ code ])
      [ ("wildcard-action", wild); ("unkeyed-response", unkeyed); ("impure-update", impure) ])

let init_bounded () =
  let fx f = Run.read ("nl/tests/unit/lint/" ^ f ^ ".nl") in
  let glob = "lint/unbounded-global-table" and rd = "lint/unbounded-read" and rk = "lint/request-keyed-table" in
  let n code src = List.length (List.filter (( = ) code) (lcodes src)) in
  Run.register "lint: bounded global table" (fun () ->
    Run.eq (n glob (fx "bounded-global-hashtbl")) 1;
    Run.eq (n glob (fx "bounded-global-mutex-hashtbl")) 1;
    Run.eq (n glob (fx "bounded-global-ok")) 0;
    Run.eq (n glob (fx "bounded-global-allow")) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" (fx "bounded-global-allow")).trust.lint_allowed 1;
    (* opaque prelude types never trigger; the other containers do, through ref, atomic, tuples, records and aliases *)
    Run.eq (n glob "(val c : (mutex (Bounded.Cache.t int int)) (Mutex.new (lambda (()) (Bounded.Cache.make ~cap:8 ()))))") 0;
    Run.eq (n glob "(val q : (mutex (Bounded.Queue.t int)) (Mutex.new (lambda (()) (Bounded.Queue.make ~cap:8))))") 0;
    Run.eq (n glob "(val b : Buffer.t (Buffer.create 16))") 1;
    Run.eq (n glob "(val r : (ref (list int)) (ref []))") 1;
    Run.eq (n glob "(val r : (ref int) (ref 0))") 0;
    Run.eq (n glob "(val p : (tuple int (Hashtbl.t int int)) (tuple 1 (Hashtbl.create 4)))") 1;
    Run.eq (n glob "(type st (record (t : (Hashtbl.t int int)) (n : int)))\n(val s : st {t (Hashtbl.create 4) n 0})") 1;
    Run.eq (n glob "(type tbl (Hashtbl.t int int))\n(val s : tbl (Hashtbl.create 4))") 1;
    Run.eq (n glob "(module M (val h : (Hashtbl.t int int) (Hashtbl.create 4)))") 1;
    match List.filter (fun (d : Nl.Diag.t) -> d.code = glob) (Testlib.diags ~strict:false (fx "bounded-global-hashtbl")) with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message
          "a module-level table with no bound grows with the input; use Bounded.Cache or Bounded.Queue, or (lint-allow unbounded-global-table \"why it is bounded\")"
    | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
  Run.register "lint: bounded read" (fun () ->
    Run.eq (n rd (fx "bounded-read")) 1;
    Run.eq (n rd (fx "bounded-read-binder")) 0;
    match List.filter (fun (d : Nl.Diag.t) -> d.code = rd) (Testlib.diags ~strict:false (fx "bounded-read")) with
    | [ d ] -> Run.eq ~show:Fun.id d.message "an unbounded read: `Int.max_int` at ~max; pass a real bound"
    | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
  Run.register "lint: bounded request key" (fun () ->
    Run.eq (n rk (fx "bounded-req-key")) 1;
    Run.eq (n rk (fx "bounded-req-key-cache")) 0;
    Run.eq (n rk "(fn f ((t : (Hashtbl.t Req.text int)) (k : Req.text)) : unit (Hashtbl.replace t k 1))") 1;
    Run.eq (n rk "(fn f ((t : (Hashtbl.t string int)) (k : string)) : unit (Hashtbl.replace t k 1))") 0;
    match List.filter (fun (d : Nl.Diag.t) -> d.code = rk) (Testlib.diags ~strict:false (fx "bounded-req-key")) with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message
          "a table keyed by request data grows with the client's requests; use Bounded.Cache or gate the key with Req.one-of?"
    | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)))

(* lock order and split critical sections, over Lock_walk *)
let init_lock () =
  let fx f = Run.read ("nl/tests/unit/lint/" ^ f ^ ".nl") in
  let nested = "lint/nested-lock" and split = "lint/split-critical-section" in
  let n code src = List.length (List.filter (( = ) code) (lcodes src)) in
  let one code src =
    match List.filter (fun (d : Nl.Diag.t) -> d.code = code) (Testlib.diags ~strict:false src) with
    | [ d ] -> d
    | ds -> failwith (Printf.sprintf "%s: expected one, got %d" code (List.length ds))
  in
  (* the reported span's source text *)
  let at src (d : Nl.Diag.t) = let s = d.primary.span in String.sub src s.start.off (s.stop.off - s.start.off) in
  let fn1 body = "(fn f ((m : (mutex int)) (n : (mutex int))) : int " ^ body ^ ")" in
  Run.register "lint: lock nested" (fun () ->
    let src = fx "lock-nested" in
    Run.eq (n nested src) 1;
    let d = one nested src in
    Run.eq ~show:Fun.id d.message
      "a lock body takes another lock; nested locks have no declared order — give both locks levels, take one lock, or (lint-allow nested-lock \"order\")";
    Run.eq ~show:Fun.id (at src d) "(Mutex.with_lock b (lambda (y) y))";
    (* through a same-file named function: reported once, at the helper's lock call *)
    let src = fx "lock-nested-named" in
    Run.eq (n nested src) 1;
    Run.eq ~show:Fun.id (at src (one nested src)) "(Mutex.with_lock b (lambda (y) y))";
    (* the report names the function holding the outer section; an allow there, or on the helper
       holding the inner call, suppresses it *)
    Run.eq ~show:(String.concat "|") (List.map (fun (f : Nl.Diag.fix) -> f.title) (one nested src).fixes)
      [ "give both locks levels (`Mutex.new ~level:1 …` outside, `~level:2 …` inside), take one lock, or (lint-allow nested-lock \"order\") on `f` or on the function holding this call" ];
    Run.eq ~show:(String.concat "|") (List.map (fun (f : Nl.Diag.fix) -> f.title) (one nested (fx "lock-nested")).fixes)
      [ "give both locks levels (`Mutex.new ~level:1 …` outside, `~level:2 …` inside), take one lock, or (lint-allow nested-lock \"order\") on `f`" ];
    List.iter
      (fun f ->
        Run.eq (n nested (fx f)) 0;
        Run.eq (Nl.Driver.analyse ~file:"t.nl" (fx f)).trust.lint_allowed 1)
      [ "lock-nested-allow-helper"; "lock-nested-allow-outer" ];
    Run.eq (n nested (fx "lock-nested-allow")) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" (fx "lock-nested-allow")).trust.lint_allowed 1;
    (* lint/nested-lock is silent for an increasing nest, and where Send errs; warns for an
       unknown level, a spelling that is also a parameter, and a non-increasing pair outside the
       error's direct path *)
    let sx f = Run.read ("nl/tests/unit/send/" ^ f ^ ".nl") in
    List.iter
      (fun (f, k) -> Run.eq ~show:(fun c -> f ^ ": " ^ string_of_int c) (n nested (sx f)) k)
      [ ("lock-order-ok", 0); ("lock-order-reversed", 0); ("lock-order-same", 0); ("lock-order-let", 0); ("lock-order-named-fn", 0);
        ("lock-order-unknown", 1); ("lock-order-shadow", 1); ("lock-order-param-spelling", 1); ("lock-order-lambda-defined", 1);
        (* the wide reach still counts a lock in a closure-returning call or in a val's
           initialiser (it runs before the section, a false warning the allow answers); Send does not err *)
        ("lock-order-arg-expr", 1); ("lock-order-init-expr", 1);
        (* a partial application in the section warns (wide reach), no error; a
           partial body the lock completes errs, so the lint is silent *)
        ("lock-order-partial", 1); ("lock-order-partial-body", 0) ];
    (* ... and the partial application gets the warning only, never the error *)
    Run.eq ~show:(String.concat ",")
      (List.filter_map (fun (d : Nl.Diag.t) -> if d.code = nested || d.code = "send/lock-order" then Some d.code else None)
         (Testlib.diags ~strict:false (sx "lock-order-partial")))
      [ nested ];
    (* a declared, non-increasing pair off the direct path: its own message, with both levels *)
    Run.eq ~show:Fun.id (one nested (sx "lock-order-lambda-defined")).message
      "a lock body defines a closure taking level 10 inside level 20; run in the section it deadlocks — raise the inner level, or (lint-allow nested-lock \"order\")";
    (* both levels declared, so the hint names the inner level *)
    Run.eq ~show:(String.concat "|") (List.map (fun (f : Nl.Diag.fix) -> f.title) (one nested (sx "lock-order-lambda-defined")).fixes)
      [ "raise the inner level, take one lock, or (lint-allow nested-lock \"order\") on `f`" ];
    (* the pair decides at its own section: [f1]'s pair is silent (10 < 20), [f2]'s (unknown [p])
       warns, so the hint names [f2] *)
    let src =
      "(val a : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 1)))\n\
       (val c : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 3)))\n\
       (fn inner ((x : int)) : int (+ x (Mutex.with_lock c (lambda (z) z))))\n\
       (fn f1 ((_ : unit)) : int (Mutex.with_lock a inner))\n\
       (fn f2 ((p : (mutex int))) : int (Mutex.with_lock p inner))"
    in
    Run.eq ~show:(String.concat "|") (List.map (fun (f : Nl.Diag.fix) -> f.title) (one nested src).fixes)
      [ "give both locks levels (`Mutex.new ~level:1 …` outside, `~level:2 …` inside), take one lock, or (lint-allow nested-lock \"order\") on `f2` or on the function holding this call" ];
    (* an inner call under several sections warns when any pair warns: the call on [c] is fine
       under [a] (10 < 20) but unknown under the parameter [p] *)
    let src =
      "(val a : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 1)))\n\
       (val c : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 3)))\n\
       (fn f ((p : (mutex int))) : int\n\
      \  (Mutex.with_lock a (lambda (x) (Mutex.with_lock p (lambda (y) (Mutex.with_lock c (lambda (z) z)))))))"
    in
    Run.eq (n nested src) 2;
    Run.eq ~show:(String.concat "|")
      (List.map (at src) (List.filter (fun (d : Nl.Diag.t) -> d.code = nested) (Testlib.diags ~strict:false src)))
      [ "(Mutex.with_lock p (lambda (y) (Mutex.with_lock c (lambda (z) z))))"; "(Mutex.with_lock c (lambda (z) z))" ];
    (* three deep, levelled: Send errs on the call on [c] under both sections, the lint is silent *)
    Run.eq
      (n nested
         "(val a : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 1)))\n\
          (val b : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 2)))\n\
          (val c : (mutex int) (Mutex.new ~level:5 (lambda ((_ : unit)) 3)))\n\
          (fn f ((_ : unit)) : int (Mutex.with_lock a (lambda (x) (Mutex.with_lock b (lambda (y) (Mutex.with_lock c (lambda (z) z)))))))")
      0;
    (* three deep: each inner call once *)
    Run.eq (n nested (fn1 "(Mutex.with_lock m (lambda (a) (Mutex.with_lock n (lambda (b) (Mutex.with_lock m (lambda (c) c))))))")) 2;
    (* sequential sections are not nested *)
    Run.eq (n nested (fn1 "(+ (Mutex.with_lock m (lambda (a) a)) (Mutex.with_lock n (lambda (b) b)))")) 0;
    Run.eq (n nested (fx "lock-split-ok")) 0);
  Run.register "lint: flight reentrant" (fun () ->
    let fr = "lint/flight-reentrant" in
    let src = fx "flight-reentrant" in
    Run.eq (n fr src) 1;
    let d = one fr src in
    Run.eq ~show:Fun.id d.message
      "the compute function calls Flight.get on the same flight; for the same key the leader waits for itself — compute the inner value first, or use another flight";
    Run.eq ~show:Fun.id (at src d) "(Eio.Flight.get fl ~now \"b\" (lambda (()) (Ok 1)))";
    Run.eq ~show:(String.concat "; ") (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes)
      [ "(lint-allow flight-reentrant \"reason\") on `f`" ];
    if String.length d.message > 160 then failwith "message over 160";
    Run.eq (n fr (fx "flight-other")) 0;
    Run.eq (n fr (fx "flight-nested-lambda")) 0;
    Run.eq (n fr (fx "flight-allowed")) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" (fx "flight-allowed")).trust.lint_allowed 1);
  Run.register "lint: quota per call" (fun () ->
    let qc = "lint/quota-per-call" in
    (* the fixture is checked beside its stub .nli *)
    let run name =
      let d = Testlib.temp_dir "nl-quota" "" in
      let w n c = Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c) in
      w "paid_stub.nli" (Run.read "nl/tests/unit/lint/paid_stub.nli");
      let src = fx name in
      let _, ds = Testlib.run ~strict:false ~send:false ~file:(Filename.concat d "t.nl") src in
      (src, List.filter (fun (x : Nl.Diag.t) -> Nl.Diag.phase x = "lint") ds)
    in
    let src, ds = run "quota-per-call" in
    (match ds with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code qc;
        Run.eq ~show:Fun.id d.message
          "a quota made at the call site bounds one call; make it once (in main or a module-level let) and pass it";
        Run.eq ~show:Fun.id (at src d) "(Quota.make ~limit:5)";
        Run.eq ~show:(String.concat "; ") (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes)
          [ "(lint-allow quota-per-call \"reason\") on `f`" ];
        if String.length d.message > 160 then failwith "message over 160"
    | _ -> failwith (Printf.sprintf "expected one lint, got %d" (List.length ds)));
    let _, ok = run "quota-per-call-ok" in
    Run.eq (List.length ok) 0;
    (* the allow is counted: suppression, not absence *)
    let d = Testlib.temp_dir "nl-quota" "" in
    Out_channel.with_open_bin (Filename.concat d "paid_stub.nli") (fun oc -> output_string oc (Run.read "nl/tests/unit/lint/paid_stub.nli"));
    Run.eq (Nl.Driver.analyse ~file:(Filename.concat d "t.nl") (fx "quota-per-call-ok")).trust.lint_allowed 1);
  (* a direct Quota.make as Https.with-quota's second argument, inside a fn or lambda body only *)
  Run.register "lint: quota per call, the Https.with-quota branch" (fun () ->
    let count src =
      let d = Testlib.temp_dir "nl-quota" "" in
      let _, ds = Testlib.run ~strict:false ~send:false ~file:(Filename.concat d "t.nl") src in
      Run.eq ~show:(String.concat ",") (List.filter_map (fun (x : Nl.Diag.t) -> if Nl.Diag.is_error x then Some x.code else None) ds) [];
      List.filter (fun (x : Nl.Diag.t) -> x.code = "lint/quota-per-call") ds
    in
    let wq q = Printf.sprintf "(Https.with-quota (Https.origin \"https://api.example.com\") %s 1)" q in
    (* the module-level idiom: silent *)
    Run.eq (List.length (count (Printf.sprintf "(val provider : Https.origin %s)\n" (wq "(Quota.make ~limit:5)")))) 0;
    (* inside a fn body: fires once, at the Quota.make *)
    let src = Printf.sprintf "(fn f ((n : int)) : Https.origin %s)\n" (wq "(Quota.make ~limit:5)") in
    (match count src with
    | [ d ] ->
        Run.eq ~show:Fun.id (at src d) "(Quota.make ~limit:5)";
        Run.eq ~show:(String.concat "; ") (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) [ "(lint-allow quota-per-call \"reason\") on `f`" ]
    | ds -> failwith (Printf.sprintf "fn: expected one lint, got %d" (List.length ds)));
    (* inside a lambda of a val, nested lambdas once *)
    Run.eq (List.length (count (Printf.sprintf "(val mk : (-> int Https.origin) (lambda ((n : int)) %s))\n" (wq "(Quota.make ~limit:5)")))) 1;
    Run.eq
      (List.length
         (count (Printf.sprintf "(val mk : (-> int (-> int Https.origin)) (lambda ((n : int)) (lambda ((m : int)) %s)))\n" (wq "(Quota.make ~limit:5)"))))
      1;
    (* a quota passed in, or let-bound outside the call, is not a direct Quota.make *)
    Run.eq (List.length (count (Printf.sprintf "(fn f ((q : Quota.t)) : Https.origin %s)\n" (wq "q")))) 0;
    (* the allow suppresses it *)
    Run.eq
      (List.length
         (count (Printf.sprintf "(fn f ((n : int)) : Https.origin (lint-allow quota-per-call \"one origin per tenant\") %s)\n" (wq "(Quota.make ~limit:5)"))))
      0);
  Run.register "lint: quota per call shapes" (fun () ->
    let count src =
      let d = Testlib.temp_dir "nl-quota" "" in
      let _, ds = Testlib.run ~strict:false ~send:false ~file:(Filename.concat d "t.nl") src in
      List.filter (fun (x : Nl.Diag.t) -> x.code = "lint/quota-per-call") ds
    in
    let user = "(fn use ((~quota : Quota.t) (s : string)) : string s)\n" in
    (* (a) an opened Quota: bare make resolves to the prelude value *)
    let a = count ("(open Quota)\n" ^ user ^ "(fn f ((s : string)) : string (use ~quota:(make ~limit:1) s))\n") in
    Run.eq (List.length a) 1;
    (* (b) a user make with a ~limit label is not Quota.make *)
    let b =
      count
        ("(type fake (record (n : int)))\n(fn make ((~limit : int)) : Quota.t (Quota.make ~limit:1))\n" ^ user
       ^ "(fn f ((s : string)) : string (use ~quota:(make ~limit:1) s))\n")
    in
    Run.eq (List.length b) 0;
    (* (c) an optional parameter before ~quota: still the quota argument *)
    let src = "(fn use2 ((?tag : string) (~quota : Quota.t) (s : string)) : string s)\n(fn f ((s : string)) : string (use2 ~quota:(Quota.make ~limit:2) s))\n" in
    match count src with
    | [ x ] ->
        let sp = x.primary.span in
        Run.eq ~show:Fun.id (String.sub src sp.start.off (sp.stop.off - sp.start.off)) "(Quota.make ~limit:2)"
    | l -> failwith (Printf.sprintf "expected one, got %d" (List.length l)));
  Run.register "lint: lock split" (fun () ->
    let src = fx "lock-split-let" in
    Run.eq (n split src) 1;
    let d = one split src in
    Run.eq ~show:Fun.id d.message
      "the read in the first lock section decides the write in the second; concurrent callers interleave between them — do both in one Mutex.swap_lock";
    Run.eq ~show:Fun.id (at src d) "(Mutex.with_lock m (lambda (v) (+ x v)))";
    (* the hint offers the allow for a fill whose work must run outside the lock *)
    Run.eq ~show:(String.concat "; ")
      (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes)
      [ "read and write in one Mutex.swap_lock body, or Eio.Flight.get when the second section stores what an I/O call computed; if the work between the sections must run outside the lock, \
         (lint-allow split-critical-section \"why\")" ];
    (* the scrutinee is the first call; no binder reaches the second *)
    let src = fx "lock-split-match" in
    Run.eq (n split src) 1;
    Run.eq ~show:Fun.id (at src (one split src)) "(Mutex.with_lock m (lambda (t) (do (Hashtbl.replace t k 1) 1)))";
    Run.eq (n split (fx "lock-split-ok")) 0;
    (* not reported: the two sections are in two functions *)
    Run.eq (n split (fx "lock-split-other-fn")) 0;
    (* a section in a non-final do position: its value is discarded, the binder does not hold it *)
    Run.eq (n split (fx "lock-split-do")) 0;
    Run.eq (n split (fx "lock-split-allow")) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" (fx "lock-split-allow")).trust.lint_allowed 1;
    (* a match binder of the first call's result, used by the second *)
    Run.eq (n split (fn1 "(match (Mutex.with_lock m (lambda (v) v)) (0 0) (k (Mutex.with_lock m (lambda (v) (+ k v)))))")) 1;
    (* an if whose condition holds the first call, or a binder of it, or a let derived from one *)
    Run.eq (n split (fn1 "(if (> (Mutex.with_lock m (lambda (v) v)) 0) (Mutex.with_lock m (lambda (v) v)) 0)")) 1;
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v)))) (if (> x 0) (Mutex.with_lock m (lambda (v) v)) 0))")) 1;
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v))) (big (> x 9))) (if big 0 (Mutex.with_lock m (lambda (v) v))))")) 1;
    (* the binder in the second section's other arguments: the mutex expression itself is not a use *)
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v)))) (Mutex.with_lock m (lambda (v) v)))")) 0;
    (* a different mutex under the same spelling (a shadowing let): keyed by binder, not by name *)
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v)))) (let ((m n)) (Mutex.with_lock m (lambda (v) (+ x v)))))")) 0;
    (* the binder shadowed before the second section *)
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v)))) (let ((x 1)) (Mutex.with_lock m (lambda (v) (+ x v)))))")) 0;
    Run.eq (n split (fn1 "(let ((x (Mutex.with_lock m (lambda (v) v)))) (Mutex.with_lock m (lambda (x) x)))")) 0;
    (* the second section's own result bound again (unused): one report, at the second *)
    Run.eq (n split (fn1 "(let ((y (Mutex.with_lock m (lambda (v) v)))) (let ((x (Mutex.with_lock m (lambda (v) (+ y v))))) x))")) 1;
    (* a single swap_lock: one section *)
    Run.eq (n split (fn1 "(Mutex.swap_lock m (lambda (v) (tuple (+ v 1) v)))")) 0;
    List.iter (fun (c, f) -> if String.length (one c (fx f)).message > 160 then failwith "message over 160") [ (nested, "lock-nested"); (split, "lock-split-let") ])

(* lint/connect-in-test and lint/deploy-fallback,
   default on and not suppressible *)
let init_deploy () =
  let errors src = List.filter (fun c -> not (String.starts_with ~prefix:"lint/" c)) (Testlib.codes src) in
  (* the file types, and the count of [code] (the same with and without --strict) *)
  let n code src = Run.eq ~show:(String.concat ",") (errors src) []; count code src in
  let one code src = match List.filter (fun (d : Nl.Diag.t) -> d.code = code) (Testlib.diags src) with [ d ] -> d | _ -> failwith code in
  let mint env = Printf.sprintf "(Deploy.%s-settings ~host:\"h\" ~port:1 ~database:\"d\" ~user:\"u\" ~password_env:\"P\")" env in
  let table =
    Printf.sprintf "(val t : Deploy.table (Deploy.table ~dev:%s ~test:%s ~staging:Deploy.no-staging ~prod:%s))\n" (mint "dev") (mint "test")
      (mint "prod")
  in
  let cfg = "(val cfg : Sql.config (Sql.make-config ~host:\"h\" ~port:5432 ~user:\"u\" ~password:(Secret.of-string \"pw\") ~database:\"d\"))\n" in
  let connect = "(match (Sql.connect (Eio.Stdenv.net env) cfg) ((Ok _) true) ((Error _) false))" in
  (* c0 connects; c(k+1) calls ck: a test-io calling ck reaches the connection through k+1 fn hops *)
  let chain =
    cfg ^ "(fn c0 ((env : Eio.env)) : bool " ^ connect ^ ")\n"
    ^ String.concat "" (List.init 3 (fun k -> Printf.sprintf "(fn c%d ((env : Eio.env)) : bool (c%d env))\n" (k + 1) k))
  in
  let k = ref 0 in
  let test_io body = incr k; Printf.sprintf "(test-io \"t%d\" (lambda ((env : Eio.env)) %s))\n" !k body in
  let cit = n "lint/connect-in-test" in
  Run.register "lint_expr: deploy connect_in_test fires directly and through 3 fn hops" (fun () ->
    Run.eq (cit (cfg ^ test_io connect)) 1;
    Run.eq (cit (chain ^ test_io "(c0 env)")) 1;
    Run.eq (cit (chain ^ test_io "(c1 env)")) 1;
    Run.eq (cit (chain ^ test_io "(c2 env)")) 1;
    (* four hops: not followed *)
    Run.eq (cit (chain ^ test_io "(c3 env)")) 0;
    (* a fn referenced, not applied, is followed too; one report per test-io *)
    Run.eq (cit (chain ^ test_io "(let ((f c0)) (and (c0 env) (c1 env)))")) 1;
    Run.eq (cit (chain ^ test_io "(c0 env)" ^ test_io "(c1 env)")) 2;
    (* a reference alone, from a test-io, is followed (the plain (test ..) twin below is silent) *)
    Run.eq (cit (chain ^ test_io "(let ((f c0)) true)")) 1;
    (* a self-recursive fn and a mutually recursive pair reached from a test-io (each (partial ..), the
       totality checker's escape): the walk terminates and fires once *)
    let self = cfg ^ "(fn r ((env : Eio.env)) : bool (partial \"t\") (if (r env) true " ^ connect ^ "))\n" in
    Run.eq (cit (self ^ test_io "(r env)")) 1;
    let pair =
      cfg ^ "(fn ping ((env : Eio.env)) : bool (partial \"t\") (if (pong env) true " ^ connect ^ "))\n"
      ^ "(fn pong ((env : Eio.env)) : bool (partial \"t\") (ping env))\n"
    in
    Run.eq (cit (pair ^ test_io "(pong env)")) 1;
    Run.eq (cit (pair ^ test_io "(ping env)")) 1;
    (* recursion that never connects terminates and is silent *)
    Run.eq (cit (cfg ^ "(fn a ((env : Eio.env)) : bool (partial \"t\") (b env))\n(fn b ((env : Eio.env)) : bool (partial \"t\") (a env))\n" ^ test_io "(a env)")) 0);
  Run.register "lint_expr: deploy connect_in_test every target" (fun () ->
    Run.eq (cit (table ^ test_io "(match (Deploy.select env t) ((Ok _) true) ((Error _) false))")) 1;
    Run.eq (cit (test_io "(let ((p Mssql.pool-read-only)) true)")) 1;
    Run.eq (cit (test_io (Printf.sprintf "(Result.is_ok (Sql.config-of env %s))" (mint "test")))) 1;
    Run.eq (cit (test_io (Printf.sprintf "(Result.is_ok (Mssql.config-of env ~tls:Mssql.Required ~trust:Mssql.Ca-bundle %s))" (mint "test")))) 1;
    (* each of the sixteen vals alone, by reference; with the five shimmed entry points below, they are all of
       Lint.connect_targets *)
    let vals =
      [ "Deploy.select"; "Sql.connect"; "Sql.connect-read-only"; "Sql.pool"; "Sql.pool-read-only"; "Sql.pool-lazy";
        "Sql.pool-read-only-lazy"; "Mssql.connect"; "Mssql.connect-read-only";
        "Mssql.pool"; "Mssql.pool-read-only"; "Sql.config-of"; "Mssql.config-of"; "Https.client-of-env";
        "Https.install"; "Https.trust-of-env" ]
    in
    List.iter (fun v -> Run.eq (v, cit (test_io ("(let ((f " ^ v ^ ")) true)"))) (v, 1)) vals;
    (* the pure entry points, shimmed by a user .nli and passed ~under_test:false, fire as well;
       so do the MSSQL connect and pool over a caller's transport (no prelude val reaches them) *)
    let shimmed =
      [ ("Nl_rt.Deploy.select_with", "(-> (~getenv : (-> string (option string))) (~under_test : bool) Deploy.table (result Deploy.selected Deploy.error))");
        ("Nl_rt_sql.config_of_with", "(-> (~getenv : (-> string (option string))) (~under_test : bool) (Deploy.settings e) (result Sql.config Deploy.error))");
        ("Nl_rt_mssql.config_of_with", "(-> (~getenv : (-> string (option string))) (~under_test : bool) (~tls : Mssql.tls) (~trust : Mssql.trust) (Deploy.settings e) (result Mssql.config Deploy.error))");
        ("Nl_rt_mssql.connect_via", "(-> (~read_only : bool) Eio.sw Eio.net Eio.clock (-> unit int) Mssql.config (result (Mssql.conn Sql.rw) Sql.error))");
        ("Nl_rt_mssql.pool_via", "(-> (~read_only : bool) Eio.sw Eio.net Eio.clock (-> unit int) Mssql.config int (result (Mssql.pool Sql.rw) Sql.error))") ]
    in
    List.iter
      (fun (ml, ty) ->
        let d = Testlib.temp_dir "nl-deploy-shim" "" in
        Out_channel.with_open_bin (Filename.concat d "m.nli") (fun oc ->
            output_string oc (Printf.sprintf "(val bypass : %s (shim %S))\n" ty ml));
        let src = "(import M (ocaml \"m.nli\"))\n" ^ test_io "(let ((f M.bypass)) true)" in
        let ds = snd (Nl.Driver.check_source ~send:false ~file:(Filename.concat d "t.nl") src) in
        Run.eq ~show:(String.concat ",")
          (List.filter_map (fun (x : Nl.Diag.t) -> if x.severity = Nl.Diag.Error then Some x.code else None) ds) [];
        Run.eq (ml, List.length (List.filter (fun (x : Nl.Diag.t) -> x.code = "lint/connect-in-test") ds)) (ml, 1))
      shimmed;
    (* a dotless shim is compared in its checked name (Env.nli_checked_ml_name), the import's path
       and the shim: `(shim "config_of_with")` under `(import Nl_rt_sql ..)` fires as Nl_rt_sql.config_of_with *)
    (let d = Testlib.temp_dir "nl-deploy-shim" "" in
     Out_channel.with_open_bin (Filename.concat d "m.nli") (fun oc ->
         output_string oc (Printf.sprintf "(val bypass : %s (shim \"config_of_with\"))\n" (List.assoc "Nl_rt_sql.config_of_with" shimmed)));
     let src = "(import Nl_rt_sql (ocaml \"m.nli\"))\n" ^ test_io "(let ((f Nl_rt_sql.bypass)) true)" in
     let ds = snd (Nl.Driver.check_source ~send:false ~file:(Filename.concat d "t.nl") src) in
     Run.eq ~show:(String.concat ",") (List.filter_map (fun (x : Nl.Diag.t) -> if x.severity = Nl.Diag.Error then Some x.code else None) ds) [];
     Run.eq (List.length (List.filter (fun (x : Nl.Diag.t) -> x.code = "lint/connect-in-test") ds)) 1);
    Run.eq (List.length Nl.Lint.connect_targets) (List.length vals + List.length shimmed));
  Run.register "lint_expr: deploy connect_in_test silent" (fun () ->
    (* make-config builds a value; nothing connects *)
    Run.eq (cit (test_io "(let ((c (Sql.make-config ~host:\"h\" ~port:1 ~user:\"u\" ~password:(Secret.of-string \"pw\") ~database:\"d\"))) true)")) 0;
    (* a plain (test ..) holds no Eio.env and is never a root, even naming a fn that connects *)
    Run.eq (cit (chain ^ "(test \"t\" (let ((f c0)) true))\n")) 0;
    (* main connects: that is where it belongs *)
    Run.eq (cit (chain ^ "(fn main ((env : Eio.env)) : unit (if (c0 env) () ()))\n")) 0;
    Run.eq (cit (chain ^ test_io "true")) 0;
    (* Https.send over Https.Test.client in a test-io (what the https fixtures do) is silent;
       Https.client-of-env fires *)
    let h = "(fn h ((r : Web.request)) : Web.response (Web.empty 200))\n" in
    let send = "(match (Https.send c (Https.get (Https.origin \"https://api.example.com\") [])) ((Outcome.Done _) true) (_ false))" in
    Run.eq (cit (h ^ test_io ("(let ((c (Https.Test.client h))) " ^ send ^ ")"))) 0;
    Run.eq (cit (test_io ("(match (Https.client-of-env env) ((Ok c) " ^ send ^ ") ((Error _) false))"))) 1;
    (* install and trust-of-env read the real store and fire; client-of-net and Test.install do
       not (a test reaches client-of-net through Test.install) *)
    Run.eq (cit (test_io "(Result.is_ok (Https.install env))")) 1;
    Run.eq (cit (test_io "(Result.is_ok (Https.trust-of-env env))")) 1;
    Run.eq (cit (h ^ test_io ("(let ((u (Https.Test.install h))) (match (Https.client-of-net (Eio.Stdenv.net env)) ((Ok c) " ^ send ^ ") ((Error _) false)))"))) 0;
    Run.eq (cit (test_io "(Result.is_ok (Https.client-of-net (Eio.Stdenv.net env)))")) 0);
  Run.register "lint_expr: deploy connect_in_test message, not suppressible" (fun () ->
    let d = one "lint/connect-in-test" (cfg ^ test_io connect) in
    Run.eq ~show:Fun.id d.message "a test-io reaches a real connection; tests run against fakes and pure parts — connect in main";
    Run.eq (String.length d.message <= 160) true;
    Run.eq (List.mem "connect-in-test" Nl.Expand.lint_names || List.mem_assoc "connect-in-test" Nl.Lint.expr_lints) false;
    (* a lint-allow naming it is refused, so nothing can carry one *)
    let allowed = cfg ^ "(fn c0 ((env : Eio.env)) : bool (lint-allow connect-in-test \"x\") " ^ connect ^ ")\n" ^ test_io "(c0 env)" in
    Run.eq (List.mem "expand/bad-form" (Testlib.codes allowed)) true);
  let pval = Printf.sprintf "(val p1 : (Deploy.settings Deploy.prod) %s)\n" (mint "prod") in
  (* p(k+1) is pk: a name reaching prod-settings through k+1 hops *)
  let pchain = pval ^ String.concat "" (List.init 3 (fun k -> Printf.sprintf "(val p%d : (Deploy.settings Deploy.prod) p%d)\n" (k + 2) (k + 1))) in
  let pick ret arms = Printf.sprintf "(fn pick ((env : Eio.env)) : %s (match (Deploy.select env t) %s))\n" ret arms in
  let dfb = n "lint/deploy-fallback" in
  let sel = "Deploy.selected" and sp = "(Deploy.settings Deploy.prod)" in
  Run.register "lint_expr: deploy deploy_fallback fires on the Error arm" (fun () ->
    Run.eq (dfb (table ^ pick sel ("((Ok s) s) ((Error _) (Deploy.Prod " ^ mint "prod" ^ "))"))) 1;
    Run.eq (dfb (table ^ pval ^ pick sel "((Ok s) s) ((Error _) (Deploy.Prod p1))")) 1;
    (* a same-file val bound to prod-settings, 1 to 3 hops; 4 is not followed *)
    Run.eq (dfb (table ^ pchain ^ pick sp "((Ok (Deploy.Prod s)) s) (_ p1)")) 1;
    Run.eq (dfb (table ^ pchain ^ pick sp "((Ok (Deploy.Prod s)) s) (_ p2)")) 1;
    Run.eq (dfb (table ^ pchain ^ pick sp "((Ok (Deploy.Prod s)) s) (_ p3)")) 1;
    Run.eq (dfb (table ^ pchain ^ pick sp "((Ok (Deploy.Prod s)) s) (_ p4)")) 0;
    (* the selection through a local, the arm through a let tail *)
    Run.eq
      (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (let ((r (Deploy.select env t))) (match r ((Ok s) s) ((Error e) (let ((x 1)) (Deploy.Prod p1))))))\n"))
      1);
  Run.register "lint_expr: deploy deploy_fallback fires on Result.value and Result.fold" (fun () ->
    Run.eq (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (Result.value (Deploy.select env t) (Deploy.Prod p1)))\n")) 1;
    Run.eq (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (let ((sel (Deploy.select env t))) (Result.value sel (Deploy.Prod p1))))\n")) 1;
    Run.eq
      (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (let ((sel (Deploy.select env t))) (Result.fold (lambda ((s : Deploy.selected)) s) (lambda ((e : Deploy.error)) (Deploy.Prod p1)) sel)))\n"))
      1;
    Run.eq (dfb (table ^ "(fn pick ((env : Eio.env)) : Deploy.selected (Result.value (Deploy.select env t) (Deploy.Test " ^ mint "test" ^ ")))\n")) 0);
  (* the fallback is judged by what it uses, not only by what it returns *)
  let on_settings = "(fn on-settings ((env : Eio.env) (s : (Deploy.settings e))) : string (Deploy.host s))\n" in
  let fn_str body = "(fn pick ((env : Eio.env)) : string " ^ body ^ ")\n" in
  Run.register "lint_expr: deploy deploy_fallback fires on production used in the fallback" (fun () ->
    (* the examples' Ok-arm shape copied into the Error arm, production passed in *)
    Run.eq (dfb (table ^ pval ^ on_settings ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env p1)))")) 1;
    (* an inline production fallback that builds a config *)
    Run.eq
      (dfb (table ^ fn_str ("(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (if (Result.is_ok (Sql.config-of env " ^ mint "prod" ^ ")) \"a\" \"b\")))")))
      1;
    (* if on Result.is_error (then-branch) and on Result.is_ok (else-branch) *)
    Run.eq
      (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (let ((sel (Deploy.select env t))) (if (Result.is_error sel) (Deploy.Prod p1) (Result.value sel (Deploy.Test " ^ mint "test" ^ ")))))\n"))
      1;
    Run.eq
      (dfb (table ^ pval ^ on_settings ^ fn_str "(let ((sel (Deploy.select env t))) (if (Result.is_ok sel) \"ok\" (on-settings env p1)))"))
      1;
    (* Option.value over Result.to_option *)
    Run.eq (dfb (table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (Option.value (Result.to_option (Deploy.select env t)) (Deploy.Prod p1)))\n")) 1;
    (* a Result.fold error function that uses production inside a call *)
    Run.eq
      (dfb (table ^ pval ^ on_settings ^ fn_str "(Result.fold (lambda ((s : Deploy.selected)) \"ok\") (lambda ((e : Deploy.error)) (on-settings env p1)) (Deploy.select env t))"))
      1;
    (* a name bound to production, used in the arm, 1 to 3 hops; 4 is not followed *)
    Run.eq (dfb (table ^ pchain ^ on_settings ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env p3)))")) 1;
    Run.eq (dfb (table ^ pchain ^ on_settings ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env p4)))")) 0);
  Run.register "lint_expr: deploy deploy_fallback silent on production read for a log line, and on no-prod" (fun () ->
    (* the production host in a log line: a reader's argument is skipped *)
    Run.eq (dfb (table ^ pval ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (String.concat \"\" [\"refused; prod is \" (Deploy.host p1)])))")) 0;
    (* no-prod, directly and through a name *)
    Run.eq (dfb (table ^ on_settings ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env Deploy.no-prod)))")) 0;
    Run.eq
      (dfb (table ^ "(val np : (Deploy.settings Deploy.prod) Deploy.no-prod)\n" ^ on_settings ^ fn_str "(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env np)))"))
      0;
    (* a parameter of production type is not followed (10 §4) *)
    Run.eq
      (dfb (table ^ on_settings ^ "(fn pick ((env : Eio.env) (q : (Deploy.settings Deploy.prod))) : string (match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env q))))\n"))
      0;
    (* the test arm in the fallback is not production *)
    Run.eq (dfb (table ^ on_settings ^ fn_str ("(match (Deploy.select env t) ((Ok _) \"ok\") ((Error _) (on-settings env " ^ mint "test" ^ ")))"))) 0);
  Run.register "lint_expr: deploy deploy_fallback silent" (fun () ->
    let rs = "(result Deploy.selected Deploy.error)" in
    Run.eq (dfb (table ^ pick rs "((Ok s) (Ok s)) ((Error e) (Error e))")) 0;
    Run.eq (dfb (table ^ pick rs "((Ok s) (Ok s)) ((Error _) (fail Deploy.Unset))")) 0;
    Run.eq (dfb (table ^ pick sel ("((Ok s) s) ((Error _) (Deploy.Test " ^ mint "test" ^ "))"))) 0;
    Run.eq (dfb (table ^ pick sel ("((Ok s) s) ((Error _) (Deploy.Dev " ^ mint "dev" ^ "))"))) 0;
    (* the production arm of a successful selection is not a fallback *)
    Run.eq (dfb (table ^ pval ^ pick sel ("((Ok (Deploy.Dev _)) (Deploy.Prod p1)) ((Ok s) s) ((Error _) (Deploy.Test " ^ mint "test" ^ "))"))) 0;
    (* a match over an unrelated result *)
    Run.eq (dfb (pval ^ "(fn g ((r : (result int string))) : (Deploy.settings Deploy.prod) (match r ((Ok _) p1) ((Error _) p1)))\n")) 0);
  Run.register "lint_expr: deploy deploy_fallback message, not suppressible" (fun () ->
    let d = one "lint/deploy-fallback" (table ^ pval ^ pick sel "((Ok s) s) ((Error _) (Deploy.Prod p1))") in
    Run.eq ~show:Fun.id d.message "the fallback for a failed environment selection is production; fail instead";
    Run.eq (String.length d.message <= 160) true;
    Run.eq (List.mem "deploy-fallback" Nl.Expand.lint_names || List.mem_assoc "deploy-fallback" Nl.Lint.expr_lints) false;
    let allowed = table ^ pval ^ "(fn pick ((env : Eio.env)) : Deploy.selected (lint-allow deploy-fallback \"x\") (match (Deploy.select env t) ((Ok s) s) ((Error _) (Deploy.Prod p1))))\n" in
    Run.eq (List.mem "expand/bad-form" (Testlib.codes allowed)) true);
  (* Eio.Stdenv.getenv?'s name is a literal at the call; a computed name or a
     bare reference is lint/env-name-literal, default on and not suppressible *)
  let enl = n "lint/env-name-literal" in
  let get body = Printf.sprintf "(fn g ((env : Eio.env) (k : string)) : (option string) %s)\n" body in
  Run.register "lint_expr: env-name-literal silent on a literal name" (fun () ->
    Run.eq (enl (get "(Eio.Stdenv.getenv? env \"APP_NOTIFY_ADDR\")")) 0;
    Run.eq (enl (get "(let ((e env)) (Eio.Stdenv.getenv? e \"A\"))")) 0);
  Run.register "lint_expr: env-name-literal fires on a computed name and a bare reference" (fun () ->
    Run.eq (enl (get "(Eio.Stdenv.getenv? env k)")) 1;
    Run.eq (enl (get "(Eio.Stdenv.getenv? env (String.concat \"\" [\"NL_\" k]))")) 1;
    Run.eq (enl (get "(let ((name \"NL_X\")) (Eio.Stdenv.getenv? env name))")) 1;
    Run.eq (enl (get "(let ((f Eio.Stdenv.getenv?)) (f env \"A\"))")) 1;
    Run.eq (enl (get "(Option.bind (Eio.Stdenv.getenv? env \"A\") (lambda ((v : string)) (Eio.Stdenv.getenv? env v)))")) 1);
  (* a partial application names no literal at the call; a pipeline is judged after its
     expansion (a literal threaded in is silent, a computed one fires); a user fn wrapping getenv? fires once, at
     the wrapper's own call, whatever its callers pass *)
  Run.register "lint_expr: env-name-literal on a partial, a pipeline and a user-fn wrapper" (fun () ->
    let partial = "(fn g ((env : Eio.env)) : (-> string (option string)) (Eio.Stdenv.getenv? env))\n" in
    Run.eq (enl partial) 1;
    Run.eq (enl (get "(-> env (Eio.Stdenv.getenv? \"A\"))")) 0;
    Run.eq (enl (get "(->> \"A\" (Eio.Stdenv.getenv? env))")) 0;
    Run.eq (enl (get "(->> k (Eio.Stdenv.getenv? env))")) 1;
    let wrapper =
      "(fn w ((env : Eio.env) (k : string)) : (option string) (Eio.Stdenv.getenv? env k))\n\
       (fn g ((env : Eio.env)) : (option string) (w env \"A\"))\n"
    in
    Run.eq (enl wrapper) 1);
  Run.register "lint_expr: env-name-literal message, not suppressible" (fun () ->
    let d = one "lint/env-name-literal" (get "(Eio.Stdenv.getenv? env k)") in
    Run.eq ~show:Fun.id d.message "the name of Eio.Stdenv.getenv? must be a string literal at the call";
    Run.eq (String.length d.message <= 120) true;
    Run.eq (List.mem "env-name-literal" Nl.Expand.lint_names || List.mem_assoc "env-name-literal" Nl.Lint.expr_lints) false;
    let allowed = "(fn g ((env : Eio.env) (k : string)) : (option string) (lint-allow env-name-literal \"x\") (Eio.Stdenv.getenv? env k))\n" in
    Run.eq (List.mem "expand/bad-form" (Testlib.codes allowed)) true);
  (* NL_DEPLOY and NL_TEST_CHILD have their own prelude path (Deploy), so
     the literal names are refused too, with a message that points at Deploy; a near name stays silent *)
  Run.register "lint_expr: env-name-literal refuses the literal NL_DEPLOY and NL_TEST_CHILD" (fun () ->
    Run.eq (enl (get "(Eio.Stdenv.getenv? env \"NL_DEPLOY\")")) 1;
    Run.eq (enl (get "(Eio.Stdenv.getenv? env \"NL_TEST_CHILD\")")) 1;
    Run.eq (enl (get "(->> \"NL_DEPLOY\" (Eio.Stdenv.getenv? env))")) 1;
    Run.eq (enl (get "(Eio.Stdenv.getenv? env \"NL_DEPLOYED\")")) 0;
    Run.eq (enl (get "(Eio.Stdenv.getenv? env \"nl_deploy\")")) 0;
    let d = one "lint/env-name-literal" (get "(Eio.Stdenv.getenv? env \"NL_DEPLOY\")") in
    Run.eq ~show:Fun.id d.message "`NL_DEPLOY` is read by Deploy (Deploy.select and the test mark), not Eio.Stdenv.getenv?";
    Run.eq (String.length d.message <= 120) true;
    let d = one "lint/env-name-literal" (get "(Eio.Stdenv.getenv? env \"NL_TEST_CHILD\")") in
    Run.eq ~show:Fun.id d.message "`NL_TEST_CHILD` is read by Deploy (Deploy.select and the test mark), not Eio.Stdenv.getenv?")

(* lint/consume-once *)
let init_consume () =
  let states = "(type opened (| Opened))\n(type closed (| Closed))\n" in
  let conn ?(decl = "(type (conn s) (record (id : int)))") () =
    states ^ decl ^ "\n"
    ^ "(fn close ((c : (conn opened))) : (conn closed) {id (. c id)})\n\
       (fn send ((c : (conn opened))) : (conn opened) {id (. c id)})\n\
       (fn quota ((c : (conn s))) : int (. c id))\n\
       (fn open-conn ((n : int)) : (conn opened) {id n})\n\
       (fn merge ((a : (conn opened)) (b : (conn opened))) : (conn opened) a)\n\
       (fn pair ((a : (conn opened)) (b : (conn closed))) : int (. a id))\n\
       (fn peek ((c : (conn opened))) : (conn opened) (borrow c) {id (. c id)})\n"
  in
  let prog = conn () in
  let code = "lint/consume-once" in
  (* every fixture types (no error) before its lint codes are read *)
  let typed src =
    let ds = Testlib.diags src in
    match List.filter Nl.Diag.is_error ds with
    | [] -> ()
    | e :: _ -> failwith ("not typed: " ^ e.code ^ ": " ^ e.message ^ "\n" ^ src)
  in
  let n src = typed src; count code src in
  let fn ?(params = "(c : (conn opened))") ret body = "(fn f (" ^ params ^ ") : " ^ ret ^ " " ^ body ^ ")\n" in
  let door =
    "(type opened (| IsOpen))\n(type closed (| IsClosed))\n(type locked (| IsLocked))\n\
     (type (door s) (gadt (Open ((name : string)) (door opened)) (Shut ((name : string)) (door closed)) (Locked ((name : string) (code : int)) (door locked))))\n\
     (fn unlock ((d : (door locked)) (code : int)) : (result (door closed) (| WrongCode))\n  \
       (match d ((Locked name c) (if (= c code) (Ok (Shut name)) (Error WrongCode)))))\n\
     (fn door-name ((d : (door s))) : string (match d ((Open name) name) ((Shut name) name) ((Locked name c) name)))\n"
  in
  let pay =
    "(type cfg opaque)\n(type pending opaque)\n(type captured opaque)\n(type (charge s) opaque)\n(type pay-err opaque)\n\
     (val confirm : (-> cfg (charge pending) (result (charge captured) pay-err)))\n\
     (val charge-id : (-> (c : (charge pending)) string) (pure) (borrow c) (audit \"reads the id field\"))\n"
  in
  let pay_n body =
    let src = "(import Pay (ocaml \"pay.nli\"))\n(fn f ((k : Pay.cfg) (c : (Pay.charge Pay.pending))) : (result (Pay.charge Pay.captured) Pay.pay-err) " ^ body ^ ")\n" in
    let t, ds = with_nli [ ("pay.nli", pay) ] src in
    (match (t, List.filter Nl.Diag.is_error ds) with
     | Some _, [] -> ()
     | _, e :: _ -> failwith ("not typed: " ^ e.Nl.Diag.code ^ ": " ^ e.message)
     | None, [] -> failwith "not typed");
    List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = code) ds)
  in
  Run.register "lint_expr: consume fires" (fun () ->
    (* a transition, then a plain use *)
    Run.eq (n (prog ^ fn "int" "(let ((_ (close c))) (quota c))")) 1;
    (* a same-state step is a transition (06 §11's stale handle) *)
    Run.eq (n (prog ^ fn "(conn opened)" "(let ((c1 (send c))) (send c))")) 1;
    (* a second transition fires once, at the second *)
    Run.eq (n (prog ^ fn "(conn closed)" "(let ((d (close c))) (close c))")) 1;
    Run.eq (n (prog ^ fn "(conn closed)" "(let ((d (close c)) (e (close c))) (close c))")) 1;
    (* Maybe: consumed on one arm of an if, used after the join *)
    Run.eq (n (prog ^ fn ~params:"(c : (conn opened)) (p : bool)" "int" "(let ((_ (if p (let ((_ (close c))) ()) ()))) (quota c))")) 1;
    (* a match arm consuming, a use after the match *)
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (o : (option int))" "int" "(let ((_ (match o ((Some _) (let ((_ (close c))) ())) (None ())))) (quota c))"))
      1;
    (* let? over a wrapped result, GADT state type (gadt-state's unlock) *)
    Run.eq
      (n (door ^ "(fn f ((d0 : (door locked)) (code : int)) : (result string (| WrongCode)) (let? ((d (unlock d0 code))) (Ok (door-name d0))))\n"))
      1;
    (* consumed before a lambda, used inside it *)
    Run.eq (n (prog ^ fn "(-> unit int)" "(let ((_ (close c))) (lambda ((u : unit)) (quota c)))")) 1;
    (* consumed and reused inside one lambda body *)
    Run.eq (n (prog ^ fn "(-> unit int)" "(lambda ((u : unit)) (let ((_ (close c))) (quota c)))")) 1;
    (* the call's arguments run first, then the call reads its bare binders *)
    Run.eq (n (prog ^ fn "int" "(pair c (close c))")) 1;
    Run.eq (n (prog ^ fn "(conn opened)" "(merge c c)")) 1;
    (* 06 §11's stale handle through a sig-sealed module (refine-6's shape) *)
    let sealed =
      "(module Conn\n  (sig (type opened) (type closed) (type (conn s))\n    (val connect : (-> string (conn opened)))\n    (val send : (-> (conn opened) string (conn opened))))\n\
      \  (type opened (| Opened))\n  (type closed (| Closed))\n  (type (conn s) (record (host : string)))\n\
      \  (fn connect ((h : string)) : (conn opened) {host h})\n  (fn send ((c : (conn opened)) (m : string)) : (conn opened) {host (. c host)}))\n\
       (open Conn)\n"
    in
    Run.eq (n (sealed ^ "(fn f ((c : (conn opened))) : (conn opened) (let ((c1 (send c \"a\")) (c2 (send c \"b\"))) c2))\n")) 1;
    Run.eq (n (sealed ^ "(fn f ((c : (conn opened))) : (conn opened) (let ((c1 (send c \"a\")) (c2 (send c1 \"b\"))) c2))\n")) 0;
    (* tests are included *)
    Run.eq (n (prog ^ "(test \"t\" (let ((c (open-conn 1)) (_ (close c))) (= (quota c) 1)))\n")) 1;
    (* a user .nli opaque type without once: a wrapped transition at position 1, then again *)
    Run.eq (pay_n "(let ((_ (Pay.confirm k c))) (Pay.confirm k c))") 1;
    (* a borrowed read after the move is a stale read *)
    Run.eq (pay_n "(let ((_ (Pay.confirm k c)) (_ (Pay.charge-id c))) (Pay.confirm k c))") 1);
  Run.register "lint_expr: consume silent" (fun () ->
    (* threading c -> c1 -> c2 *)
    Run.eq (n (prog ^ fn "(conn closed)" "(let ((c1 (send c)) (c2 (send c1))) (close c2))")) 0;
    (* each arm transitions once, no use after *)
    Run.eq (n (prog ^ fn ~params:"(c : (conn opened)) (p : bool)" "(conn closed)" "(if p (close c) (close (send c)))")) 0;
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (o : (option int))" "(conn closed)" "(match o ((Some _) (close c)) (None (close (send c))))"))
      0;
    (* uses that are not transitions *)
    Run.eq (n (prog ^ fn "int" "(let ((a (quota c)) (b (quota c))) (+ a b))")) 0;
    (* a use before the transition *)
    Run.eq (n (prog ^ fn "(conn closed)" "(let ((a (quota c))) (close c))")) 0;
    (* shadowing: the rebinding is a new binder *)
    Run.eq (n (prog ^ fn "int" "(let ((c (close c))) (quota c))")) 0;
    (* no binder *)
    Run.eq (n (prog ^ fn ~params:"(k : int)" "(conn closed)" "(close (open-conn k))")) 0;
    (* the callee borrows its parameter *)
    Run.eq (n (prog ^ fn "int" "(let ((_ (peek c))) (quota c))")) 0;
    (* not reported: a transition on an outer binder inside a lambda *)
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (xs : (list int))" "int" "(let ((_ (List.iter (lambda ((x : int)) (let ((_ (send c))) ())) xs))) (quota c))"))
      0;
    (* a guard reads; it does not consume *)
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (o : (option int))" "int" "(match o ((Some _) (if (= (quota (send c)) 0) 1 2)) (None (quota c)))"))
      0;
    (* the .nli borrowed val before the transition *)
    Run.eq (pay_n "(let ((_ (Pay.charge-id c))) (Pay.confirm k c))") 0;
    (* GADT data indices are not states: head then tail of one vector *)
    let vec =
      "(type z (| Z))\n(type (s n) (| (S n)))\n(type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n\
       (fn head ((v : (vec (s n) a))) : a (match v ((Cons x xs) x)))\n\
       (fn tail ((v : (vec (s n) a))) : (vec n a) (match v ((Cons x xs) xs)))\n"
    in
    Run.eq (n (vec ^ "(fn f ((v : (vec (s (s z)) int))) : int (let ((t (tail v))) (+ (head v) (head t))))\n")) 0;
    let expr =
      "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a))))\n\
       (fn wrap ((e : (expr int))) : (expr int) (If (Bool true) e e))\n"
    in
    Run.eq (n (expr ^ "(fn f ((e : (expr int))) : (expr int) (let ((a (wrap e))) (wrap e)))\n")) 0;
    (* prelude phantom kinds are never tracked *)
    Run.eq
      (n "(fn f ((z : (Tz.t Tz.utc)) (i : Instant.t)) : bool (let ((a (Datetime.in-zone z i)) (b (Datetime.in-zone z i))) true))\n")
      0;
    (* a re-tagger over an unshimmed .nli container is not a transition *)
    let queue = "(type (queue a) opaque)\n(val push : (-> (queue a) a (queue a)))\n" in
    let t, ds =
      with_nli [ ("q.nli", queue) ]
        "(import Q (ocaml \"q.nli\"))\n(fn f ((q : (Q.queue int))) : (Q.queue int) (let ((a (Q.push q 1))) (Q.push q 2)))\n"
    in
    Run.eq (t <> None && not (List.exists Nl.Diag.is_error ds)) true;
    Run.eq (List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = code) ds)) 0);
  Run.register "lint_expr: consume once types and allows" (fun () ->
    (* a once type shows the once errors, never the lint *)
    let once = conn ~decl:"(type (conn s) once (record (id : int)))" () ^ fn "int" "(let ((_ (close c))) (quota c))" in
    let cs = Testlib.codes once in
    Run.eq (List.mem "once/reused" cs) true;
    Run.eq (List.mem code cs) false;
    (* the carrier's allow *)
    let fn_allowed = prog ^ "(fn f ((c : (conn opened))) : int (lint-allow consume-once \"value type\") (let ((_ (close c))) (quota c)))\n" in
    Run.eq (n fn_allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" fn_allowed).trust.lint_allowed 1;
    (* the type's allow, counted once *)
    let ty_allowed =
      conn ~decl:"(type (conn s) (lint-allow consume-once \"value type\") (record (id : int)))" ()
      ^ fn "int" "(let ((_ (close c))) (quota c))"
      ^ "(fn g ((c : (conn opened))) : (conn closed) (let ((d (close c))) (close c)))\n"
    in
    Run.eq (n ty_allowed) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" ty_allowed).trust.lint_allowed 1;
    (* an unrelated allow does not count *)
    let other = prog ^ "(fn f ((c : (conn opened))) : int (lint-allow consume-once \"value type\") (let ((a (quota c))) (quota c)))\n" in
    Run.eq (n other) 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" other).trust.lint_allowed 0);
  Run.register "lint_expr: consume message" (fun () ->
    let one src =
      typed src;
      match List.filter (fun (d : Nl.Diag.t) -> d.code = code) (Testlib.diags src) with [ d ] -> d | ds -> failwith (Printf.sprintf "%d fires" (List.length ds))
    in
    let d = one (prog ^ fn "int" "(let ((_ (close c))) (quota c))") in
    Run.eq ~show:Fun.id d.message "`c` is used after `close` moved it to a new state; declare `(type (conn s) once …)` to make reuse an error";
    Run.eq ~show:Fun.id (match d.fixes with [ h ] -> h.title | _ -> "")
      "declare the type once, add (borrow c) to `close`, or (lint-allow consume-once \"reason\") on `f` or on the type";
    Run.eq (d.severity = Nl.Diag.Warning) true;
    (* a test has no carrier: the hint drops "on `f`" *)
    let t = one (prog ^ "(test \"t\" (let ((c (open-conn 1)) (_ (close c))) (= (quota c) 1)))\n") in
    Run.eq ~show:Fun.id (match t.fixes with [ h ] -> h.title | _ -> "")
      "declare the type once, add (borrow c) to `close`, or (lint-allow consume-once \"reason\") on the type";
    (* long names are clipped to 20 bytes each: at most 154 bytes *)
    let long =
      states
      ^ "(type (connection-handle-of-db state) (record (id : int)))\n\
         (fn close-the-connection-now ((c : (connection-handle-of-db opened))) : (connection-handle-of-db closed) {id (. c id)})\n\
         (fn f ((a-very-long-connection-name : (connection-handle-of-db opened))) : int\n  \
           (let ((_ (close-the-connection-now a-very-long-connection-name))) (. a-very-long-connection-name id)))\n"
    in
    let d = one long in
    Run.eq ~show:Fun.id d.message
      "`a-very-long-conne…` is used after `close-the-connect…` moved it to a new state; declare `(type (connection-handl… once …)` to make reuse an error";
    Run.eq (String.length d.message <= 160) true;
    Run.eq (String.is_valid_utf_8 d.message) true;
    Run.eq (String.ends_with ~suffix:"." d.message) false);
  (* consume-once: hints, a value borrowed and consumed in one call, match guards, classification *)
  let hint_of ds = match List.filter (fun (d : Nl.Diag.t) -> d.code = code) ds with [ d ] -> (match d.fixes with [ h ] -> h.title | _ -> "") | ds -> failwith (Printf.sprintf "%d fires" (List.length ds)) in
  let nli_ds files src =
    let t, ds = with_nli files src in
    (match (t, List.filter Nl.Diag.is_error ds) with
     | Some _, [] -> ()
     | _, e :: _ -> failwith ("not typed: " ^ e.Nl.Diag.code ^ ": " ^ e.message)
     | None, [] -> failwith "not typed");
    ds
  in
  let nli_n files src = List.length (List.filter (fun (d : Nl.Diag.t) -> d.code = code) (nli_ds files src)) in
  Run.register "lint_expr: consume hint names the callee parameter" (fun () ->
    (* The binder `h` is not `close-it`'s parameter `conn`; the hint names the parameter *)
    let src = prog ^ "(fn close-it ((conn : (conn opened))) : (conn closed) {id (. conn id)})
" ^ fn ~params:"(h : (conn opened))" "int" "(let ((_ (close-it h))) (quota h))" in
    typed src;
    Run.eq ~show:Fun.id (hint_of (Testlib.diags src))
      "declare the type once, add (borrow conn) to `close-it`, or (lint-allow consume-once \"reason\") on `f` or on the type";
    (* a named .nli parameter: its (borrow ..) needs an (audit ..) *)
    let pay2 = pay ^ "(val settle : (-> (ch : (charge pending)) (charge captured)))\n" in
    let src2 = "(import Pay (ocaml \"pay.nli\"))\n(fn f ((c : (Pay.charge Pay.pending))) : (Pay.charge Pay.captured) (let ((_ (Pay.settle c))) (Pay.settle c)))\n" in
    Run.eq ~show:Fun.id (hint_of (nli_ds [ ("pay.nli", pay2) ] src2))
      "declare the type once, add (borrow ch) (audit \"…\") to `Pay.settle`, or (lint-allow consume-once \"reason\") on `f` or on the type";
    (* an unnamed .nli parameter: name it first *)
    let src3 = "(import Pay (ocaml \"pay.nli\"))\n(fn f ((k : Pay.cfg) (c : (Pay.charge Pay.pending))) : (result (Pay.charge Pay.captured) Pay.pay-err) (let ((_ (Pay.confirm k c))) (Pay.confirm k c)))\n" in
    Run.eq ~show:Fun.id (hint_of (nli_ds [ ("pay.nli", pay) ] src3))
      "declare the type once, name parameter 2 of `Pay.confirm` and add (borrow <name>) (audit \"…\"), or (lint-allow consume-once \"reason\") on `f` or on the type");
  Run.register "lint_expr: consume borrowed and consumed in one call" (fun () ->
    (* One binder at a borrowed and at a consuming position of one call fires in either order *)
    let swaps =
      prog
      ^ "(fn swap ((keep : (conn opened)) (old : (conn opened))) : (conn closed) (borrow keep) {id (. old id)})\n\
         (fn swap2 ((old : (conn opened)) (keep : (conn opened))) : (conn closed) (borrow keep) {id (. old id)})\n"
    in
    Run.eq (n (swaps ^ fn "(conn closed)" "(swap c c)")) 1;
    Run.eq (n (swaps ^ fn "(conn closed)" "(swap2 c c)")) 1;
    (* a plain (non-transition) read beside the consumption, in either order *)
    Run.eq (n (prog ^ "(fn tag ((n : int) (c : (conn opened))) : (conn closed) {id n})\n" ^ fn "(conn closed)" "(tag (quota c) c)")) 0;
    Run.eq (n (swaps ^ fn ~params:"(c : (conn opened)) (d : (conn opened))" "(conn closed)" "(swap c d)")) 0);
  Run.register "lint_expr: consume match guards" (fun () ->
    (* A transition in a (when ..) guard is a read, not a consumption *)
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (o : (option int))" "int" "(match o ((Some _) (when (= (quota (send c)) 0)) (quota c)) (_ (quota c)))"))
      0;
    (* a consumption before the match, then a guard read: a stale read *)
    Run.eq
      (n (prog ^ fn ~params:"(c : (conn opened)) (o : (option int))" "int" "(let ((_ (close c))) (match o ((Some _) (when (= (quota c) 0)) 1) (_ 2)))"))
      1);
  Run.register "lint_expr: consume classification" (fun () ->
    let tok decl = "(type pending opaque)\n(type done opaque)\n" ^ decl ^ "\n(val finish : (-> (tok pending) (tok done)))\n" in
    let reuse = "(import Q (ocaml \"q.nli\"))\n(fn f ((t : (Q.tok Q.pending))) : (Q.tok Q.done) (let ((a (Q.finish t))) (Q.finish t)))\n" in
    (* A shimmed .nli type tracks its (phantom ..) parameters *)
    Run.eq (nli_n [ ("q.nli", tok "(type (tok s) opaque (shim \"int\") (phantom s))") ] reuse) 1;
    (* a shimmed .nli type without (phantom ..) is not tracked *)
    Run.eq (nli_n [ ("q.nli", tok "(type (tok s) opaque (shim \"Queue.t\"))") ] reuse) 0;
    (* a transparent .nli record with a parameter its fields do not use is tracked *)
    Run.eq (nli_n [ ("q.nli", tok "(type (tok s) (record (id : int)))") ] reuse) 1;
    (* a local record whose parameter occurs only under (list s) is not phantom: not tracked *)
    let box =
      states ^ "(type (box s) (record (v : (list s))))\n(fn seal ((b : (box opened))) : (box closed) {v []})\n"
    in
    Run.eq (n (box ^ "(fn f ((b : (box opened))) : (box closed) (let ((a (seal b))) (seal b)))\n")) 0);
  (* consume-once: sig-exported callees, recursive phantoms, declined reports *)
  let sealed_conn borrow =
    "(module Conn\n  (sig (type opened) (type closed) (type (conn s))\n    (val connect : (-> string (conn opened)))\n"
    ^ (if borrow then "    (val send : (-> (c : (conn opened)) string (conn opened)) (borrow c)))\n"
       else "    (val send : (-> (conn opened) string (conn opened))))\n")
    ^ "  (type opened (| Opened))\n  (type closed (| Closed))\n  (type (conn s) (record (host : string)))\n\
      \  (fn connect ((h : string)) : (conn opened) {host h})\n"
    ^ "  (fn send ((c : (conn opened)) (m : string)) : (conn opened)" ^ (if borrow then " (borrow c)" else "") ^ " {host (. c host)}))\n"
  in
  let stale = "(fn f ((h : (Conn.conn Conn.opened))) : (Conn.conn Conn.opened) (let ((h1 (Conn.send h \"a\")) (h2 (Conn.send h \"b\"))) h2))\n" in
  Run.register "lint_expr: consume hint for a sig-exported callee" (fun () ->
    (* Modules.match_sig requires the sig val's (borrow ..) to equal the definition's: the hint
       names both, and the parameter to name in the sig *)
    let src = sealed_conn false ^ stale in
    typed src;
    Run.eq ~show:Fun.id (hint_of (Testlib.diags src))
      "declare the type once, add (borrow c) to `Conn.send` and to its sig val (name the parameter there), or (lint-allow consume-once \"reason\") on `f` or on the type";
    (* following the hint: no error, no lint *)
    Run.eq (n (sealed_conn true ^ stale)) 0;
    (* a file sig exports a top-level fn the same way *)
    let fsig =
      "(sig T (type opened) (type closed) (type (conn s)) (val close : (-> (conn opened) (conn closed))) (val quota : (-> (conn s) int))\n\
      \  (val f : (-> (conn opened) int)))\n"
      ^ states ^ "(type (conn s) (record (id : int)))\n(fn close ((c : (conn opened))) : (conn closed) {id (. c id)})\n(fn quota ((c : (conn s))) : int (. c id))\n"
      ^ fn "int" "(let ((_ (close c))) (quota c))"
    in
    typed fsig;
    Run.eq ~show:Fun.id (hint_of (Testlib.diags fsig))
      "declare the type once, add (borrow c) to `close` and to its sig val (name the parameter there), or (lint-allow consume-once \"reason\") on `f` or on the type";
    (* a module without a sig: the fn alone *)
    let open_mod =
      "(module Conn\n  (type opened (| Opened))\n  (type (conn s) (record (host : string)))\n\
      \  (fn send ((c : (conn opened)) (m : string)) : (conn opened) {host (. c host)}))\n"
    in
    let src2 = open_mod ^ stale in
    typed src2;
    Run.eq ~show:Fun.id (hint_of (Testlib.diags src2))
      "declare the type once, add (borrow c) to `Conn.send`, or (lint-allow consume-once \"reason\") on `f` or on the type");
  Run.register "lint_expr: consume recursive phantom" (fun () ->
    (* A parameter that occurs only at its own position of the type's self-application is phantom *)
    let req =
      "(type draft (| Draft))\n(type final (| Final))\n(type (req s) (| (Base string) (With (req s) string)))\n\
       (fn promote ((r : (req draft))) : (req final) (Base \"x\"))\n"
    in
    Run.eq (n (req ^ "(fn f ((r : (req draft))) : (req final) (let ((a (promote r))) (promote r)))\n")) 1;
    Run.eq (n (req ^ "(fn f ((r : (req draft))) : (req final) (let ((a (promote r))) a))\n")) 0;
    (* a different position of a self-application is a use: not tracked *)
    let swap =
      "(type draft (| Draft))\n(type final (| Final))\n(type (req s t) (| (Base string) (Swap (req t s) string)))\n\
       (fn promote ((r : (req draft final))) : (req final draft) (Base \"x\"))\n"
    in
    Run.eq (n (swap ^ "(fn f ((r : (req draft final))) : (req final draft) (let ((a (promote r))) (promote r)))\n")) 0;
    (* a payload beside the self-application is a real use: not tracked *)
    let tree =
      "(type draft (| Draft))\n(type final (| Final))\n(type (tree a) (| Leaf (Node (tree a) a (tree a))))\n\
       (fn promote ((t : (tree draft))) : (tree final) Leaf)\n"
    in
    Run.eq (n (tree ^ "(fn f ((t : (tree draft))) : (tree final) (let ((a (promote t))) (promote t)))\n")) 0);
  Run.register "lint_expr: consume report declined" (fun () ->
    (* A report the caller declines (a macro template node) does not mark the binder: the
       next stale use is offered again; a report taken does *)
    let f = Testlib.tast_file ~name:"t" (prog ^ fn "int" "(let ((_ (close c)) (a (quota c))) (quota c))") in
    let fns = List.concat_map (function Nl.Tast.TFn fs -> fs | _ -> []) f.tops in
    let sig_of p = List.find_opt (fun (fn : Nl.Tast.fn) -> Some fn.name = List.nth_opt (List.rev p) 0) fns in
    let root = (List.find (fun (fn : Nl.Tast.fn) -> fn.name = "f") fns).body in
    let calls = ref 0 in
    let go first =
      calls := 0;
      Nl.Consume_lint.check f ~sig_of ~report:(fun ~also:_ ~node:_ _ -> incr calls; if !calls = 1 then first else true) root;
      !calls
    in
    Run.eq (go false) 2;
    Run.eq (go true) 1)

(* a generic store hides the key type at Hashtbl.replace, so the
   global's declared table type is checked *)
let init_request_keyed_global () =
  let rk = "lint/request-keyed-table" in
  let n code src = List.length (List.filter (( = ) code) (lcodes src)) in
  let prog key =
    Printf.sprintf
      "(val tbl : (mutex (Hashtbl.t %s int)) (lint-allow unbounded-global-table \"reset at a bound\") (Mutex.new (lambda ((_ : unit)) (Hashtbl.create 16))))\n\
       (fn store ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k) (x : v)) : unit\n\
      \  (Mutex.with_lock c (lambda (t) (Hashtbl.replace t key x))))\n"
      key
  in
  Run.register "lint: a generic store over a request-keyed global fires request-keyed-table" (fun () ->
      Run.eq ~show:string_of_int (n rk (prog "Req.text")) 1;
      Run.eq ~show:string_of_int (n rk (prog "int")) 0);
  (* growing_container's traversal finds the key under tuples, record fields and
     aliases too; a direct replace on a reported global stays silent at the call (one warning, one allow) *)
  Run.register "lint: request-keyed global through tuple, record, alias; one warning" (fun () ->
      let allow = "(lint-allow unbounded-global-table \"reset at a bound\")" in
      Run.eq ~show:string_of_int
        (n rk (Printf.sprintf "(val p : (tuple int (Hashtbl.t Req.text int)) %s (tuple 1 (Hashtbl.create 4)))" allow)) 1;
      Run.eq ~show:string_of_int
        (n rk (Printf.sprintf "(val p : (tuple int (Hashtbl.t int int)) %s (tuple 1 (Hashtbl.create 4)))" allow)) 0;
      Run.eq ~show:string_of_int
        (n rk (Printf.sprintf "(type st (record (t : (Hashtbl.t Req.text int)) (n : int)))\n(val s : st %s {t (Hashtbl.create 4) n 0})" allow)) 1;
      Run.eq ~show:string_of_int
        (n rk (Printf.sprintf "(type tbl (Hashtbl.t Req.text int))\n(val s : tbl %s (Hashtbl.create 4))" allow)) 1;
      Run.eq ~show:string_of_int
        (n rk (Printf.sprintf "(type key (tuple Req.text int))\n(val s : (mutex (Hashtbl.t key int)) %s (Mutex.new (lambda ((_ : unit)) (Hashtbl.create 4))))" allow)) 1;
      let direct =
        Printf.sprintf "(val h : (Hashtbl.t Req.text int) %s (Hashtbl.create 4))\n(fn f ((k : Req.text)) : unit (Hashtbl.replace h k 1))" allow
      in
      Run.eq ~show:string_of_int (n rk direct) 1;
      let allowed =
        "(val h : (Hashtbl.t Req.text int) (lint-allow unbounded-global-table \"reset at a bound\") (lint-allow request-keyed-table \"bounded\") (Hashtbl.create 4))\n\
         (fn f ((k : Req.text)) : unit (Hashtbl.replace h k 1))"
      in
      Run.eq ~show:string_of_int (n rk allowed) 0)
