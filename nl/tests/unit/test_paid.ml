(* the [(paid n)] .nli attribute. A paid value's call is charged to its [~quota] by a compiler wrapper;
   every reach of the value prints that wrapper. *)
let show = String.concat ","
(* whitespace collapsed; ocamlformat's optional leading bar of a one-line match dropped *)
let flat s = Str.global_replace (Str.regexp_string "with | ") "with " (Str.global_replace (Str.regexp "[ \n]+") " " s)
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let count hay needle =
  let n = String.length needle in
  let rec go i acc = if i + n > String.length hay then acc else if String.sub hay i n = needle then go (i + n) (acc + 1) else go (i + 1) acc in
  go 0 0

let stub =
  "(val chat : (-> (~quota : Quota.t) string (result string string)) (shim \"Paid_stub.chat\") (paid 3))\n\
   (val ping : (-> (~quota : Quota.t) string (result string string)) (shim \"Paid_stub.ping\") (paid))\n\
   (val risky : (-> (~quota : Quota.t) string (result string string)) (shim \"Paid_stub.risky\") (catch string) (paid 2))\n"

(* a refined paid value: a boundary --runtime-checks instruments *)
let chatn =
  "(val chatn : (-> (~quota : Quota.t) {n : int | (> n 0)} (result string string)) (shim \"Paid_stub.chatn\") (paid 3))\n"

let imp = "(import P (ocaml \"paid.nli\"))\n"

(* [src] checked as [t.nl] in a fresh directory holding the given (name, text) files *)
let with_files files src =
  let d = Testlib.temp_dir "nl-paid" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

let errors ds = List.filter Nl.Diag.is_error ds
let msgs ds = List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) (errors ds)

(* the emitted OCaml of [src] over [paid.nli], whitespace collapsed *)
let emitted ?(runtime_checks = false) ?(files = [ ("paid.nli", stub) ]) src =
  match with_files files src with
  | Some f, ds when errors ds = [] -> ( match Nl.Emit_file.file ~runtime_checks f with Ok o -> flat o.ml | Error ds -> failwith (show (msgs ds)))
  | _, ds -> failwith (show (msgs ds))

(* the emitted OCaml through the driver, under [target] and [mode] *)
let emitted_via ?target ?mode src =
  let d = Testlib.temp_dir "nl-paid" "" in
  Out_channel.with_open_bin (Filename.concat d "paid.nli") (fun oc -> output_string oc stub);
  Fun.protect
    ~finally:(fun () -> Nl.Target.current := Nl.Target.Ocaml)
    (fun () ->
      match Nl.Driver.check_and_emit ?target ?mode ~send:false ~file:(Filename.concat d "t.nl") src with
      | _, Ok o -> flat o.ml
      | a, Error () -> failwith (show (msgs a.diags)))

let errs_of nli = errors (snd (with_files [ ("paid.nli", nli) ] imp))
let one_error nli code msg = Run.eq ~show (msgs (errs_of nli)) [ code ^ ": " ^ msg ]
let ty = "(-> (~quota : Quota.t) string (result string string))"

(* every [Paid_stub.chat] of [ml] is the call in a [Spent] arm: nothing reaches the shim uncharged *)
let all_charged ml =
  let n = count ml "Paid_stub.chat" in
  if n = 0 then failwith ("no call of the shim in:\n" ^ ml);
  Run.eq ~show:string_of_int (count ml "Nl_rt.Quota.Spent -> Paid_stub.chat") n;
  contains ml "Nl_rt.Quota.spend"

(* (a) first-class partial, (b) bare value as an argument and let-bound, (c) under (open P), (d) a
   user fn re-export used first-class, (e) a labelled partial the typer eta-expands *)
let reaches =
  [ "(fn f ((q : Quota.t) (xs : (list string))) : (list (result string string)) (List.map (P.chat ~quota:q) xs))\n";
    "(fn apply ((k : " ^ ty ^ ") (q : Quota.t)) : (result string string) (k ~quota:q \"x\"))\n\
     (fn f ((q : Quota.t)) : (result string string) (apply P.chat q))\n\
     (fn g ((q : Quota.t)) : (result string string) (let ((p P.chat)) (p ~quota:q \"x\")))\n";
    "(open P)\n(fn f ((q : Quota.t)) : (result string string) (chat ~quota:q \"x\"))\n";
    "(fn c ((q : Quota.t) (s : string)) : (result string string) (P.chat ~quota:q s))\n\
     (fn f ((q : Quota.t) (xs : (list string))) : (list (result string string)) (List.map (c q) xs))\n";
    "(fn f ((q : Quota.t)) : (result string string) (let ((p (P.chat \"x\"))) (p ~quota:q)))\n" ]

let init () =
  Run.register "paid: full application prints the wrapper" (fun () ->
    let ml = emitted (imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.chat ~quota:q \"x\"))\n") in
    contains ml
      "match Nl_rt.Quota.spend q 3 with Nl_rt.Quota.Spent -> Paid_stub.chat \"x\" | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.chat\"");

  (* the wrapper is target- and mode-independent; (open P) keeps the qualified name *)
  Run.register "paid: the wrapper under --target melange and --module" (fun () ->
    let src = imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.chat ~quota:q \"x\"))\n" in
    let wrap = "match Nl_rt.Quota.spend q 3 with Nl_rt.Quota.Spent -> Paid_stub.chat \"x\" | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.chat\"" in
    let mel = emitted_via ~target:Nl.Target.Melange src in
    contains mel "Nl_rt.Quota.spend";
    contains mel wrap;
    let md = emitted_via ~mode:(Nl.Emit_file.Module { into = "."; allow_runtime = false }) src in
    contains md wrap;
    let ml = emitted (imp ^ "(open P)\n(fn f ((q : Quota.t)) : (result string string) (chat ~quota:q \"x\"))\n") in
    contains ml "Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.chat\"");

  Run.register "paid: (paid) is (paid 1)" (fun () ->
    let ml = emitted (imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.ping ~quota:q \"x\"))\n") in
    contains ml
      "match Nl_rt.Quota.spend q 1 with Nl_rt.Quota.Spent -> Paid_stub.ping \"x\" | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.ping\"");

  Run.register "paid: catch string inside paid" (fun () ->
    let ml = emitted (imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.risky ~quota:q \"x\"))\n") in
    contains ml
      "match Nl_rt.Quota.spend q 2 with Nl_rt.Quota.Spent -> ( match Paid_stub.risky \"x\" with v -> Ok v | exception e -> Error (Printexc.to_string e)) | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.risky\"");

  (* arguments, the quota included, are evaluated in order before the charge *)
  Run.register "paid: non-trivial args are let-bound before the charge" (fun () ->
    let ml =
      emitted
        (imp
       ^ "(fn mk ((_ : unit)) : Quota.t (Quota.make ~limit:5))\n\
          (fn g ((_ : unit)) : string \"y\")\n\
          (fn f ((_ : unit)) : (result string string) (P.chat ~quota:(mk ()) (g ())))\n")
    in
    contains ml
      "let t1 = mk () in let t2 = g () in match Nl_rt.Quota.spend t1 3 with Nl_rt.Quota.Spent -> Paid_stub.chat t2 | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.chat\"";
    (* a partial application: its arguments are bound once, before the eta lambda, quota first *)
    let ml =
      emitted
        (imp
       ^ "(fn mk ((_ : unit)) : Quota.t (Quota.make ~limit:5))\n\
          (fn f ((xs : (list string))) : (list (result string string)) (List.map (P.chat ~quota:(mk ())) xs))\n")
    in
    contains ml "(let arg1 = mk () in fun arg2 -> match Nl_rt.Quota.spend arg1 3 with Nl_rt.Quota.Spent -> Paid_stub.chat arg2 |");

  Run.register "paid: every reach prints the wrapper" (fun () ->
    List.iter (fun src -> all_charged (emitted (imp ^ src))) reaches;
    (* first-class: the eta parameter list begins with ~quota *)
    contains (emitted (imp ^ "(val k : " ^ ty ^ " P.chat)\n")) "fun ~quota arg1 -> match Nl_rt.Quota.spend quota 3 with";
    (* a labelled partial: the typer's eta lambda is not contracted back to a bare partial call *)
    contains (emitted (imp ^ List.nth reaches 4)) "fun ~quota -> match Nl_rt.Quota.spend quota 3 with Nl_rt.Quota.Spent -> Paid_stub.chat \"x\"");

  Run.register "paid: --runtime-checks keeps the wrapper" (fun () ->
    List.iter (fun src -> all_charged (emitted ~runtime_checks:true (imp ^ src))) reaches;
    (* a refined paid value is an instrumented boundary: the check runs, then the charged call *)
    let ml =
      emitted ~runtime_checks:true ~files:[ ("paid.nli", stub ^ chatn) ]
        (imp
       ^ "(fn f ((q : Quota.t) (n : int)) : (result string string) (P.chatn ~quota:q n))\n\
          (fn g ((q : Quota.t) (xs : (list int))) : (list (result string string)) (List.map (P.chatn ~quota:q) xs))\n")
    in
    Run.eq ~show:string_of_int (count ml "Paid_stub.chatn") (count ml "Nl_rt.Quota.Spent -> Paid_stub.chatn");
    Run.eq ~show:string_of_int (count ml "Nl_rt.Quota.Spent -> Paid_stub.chatn") 2);

  Run.register "paid: shape errors" (fun () ->
    let want = "`chat` is declared `(paid n)`; its type is `(-> (~quota : Quota.t) P\xe2\x80\xa6 (result T string))`" in
    let v t attrs = Printf.sprintf "(val chat : %s (shim \"Paid_stub.chat\") %s)\n" t attrs in
    one_error (v "(-> string (~quota : Quota.t) (result string string))" "(paid)") "nli/paid-shape" want;
    one_error (v "(-> (~quota : int) string (result string string))" "(paid)") "nli/paid-shape" want;
    one_error (v "(-> (quota : Quota.t) string (result string string))" "(paid)") "nli/paid-shape" want;
    one_error ("(type err (| Boom))\n" ^ v "(-> (~quota : Quota.t) string (result string err))" "(paid)") "nli/paid-shape" want;
    one_error (v "(-> (~quota : Quota.t) string (option string))" "(paid)") "nli/paid-shape" want;
    one_error (v "(result string string)" "(paid)") "nli/paid-shape" want;
    one_error (v ty "(paid) (pure)") "nli/paid-shape" "a paid value is not pure";
    one_error (v "(-> (~quota : Quota.t) string (option string))" "(catch) (paid)") "nli/paid-shape"
      "(paid) with (catch): the result is an option, not a result";
    (* a typed catch row does not combine with (paid n); one diagnostic, from paid_check *)
    one_error (v "(-> (~quota : Quota.t) string (result string (| Not_found)))" "(catch Not_found) (paid)") "nli/paid-shape"
      "(paid n) with a typed catch row: (paid) needs (catch string)";
    (* the quota error cannot satisfy a refinement of the whole result *)
    let refined = "`chat` is declared `(paid n)`; its result carries a refinement the quota error cannot satisfy; refine the Ok payload instead" in
    one_error (v "(-> (~quota : Quota.t) string {r : (result string string) | true})" "(paid 2)") "nli/paid-shape" refined;
    one_error (v "(-> (~quota : Quota.t) (-> string {r : (result int string) | true}))" "(paid)") "nli/paid-shape" refined;
    (* accepted: a refined Ok payload, a nested arrow, (catch string) *)
    List.iter
      (fun nli -> Run.eq ~show (msgs (errs_of nli)) [])
      [ v "(-> (~quota : Quota.t) string (result {n : int | (> n 0)} string))" "(paid 2)";
        v "(-> (~quota : Quota.t) (-> string int (result int string)))" "(paid)";
        v ty "(catch string) (paid 4) (partial)";
        v "(-> (~quota : Quota.t) (result string string))" "(paid)" ];
    List.iter
      (fun a ->
        match errs_of (v ty a) with
        | [ d ] ->
            Run.eq ~show:Fun.id d.code "parse/bad-form";
            Run.eq ~show:(Option.value ~default:"-") d.expected (Some "(paid n)")
        | ds -> failwith (show (msgs ds)))
      [ "(paid 0)"; "(paid -1)"; "(paid x)"; "(paid 1 2)"; "(paid 1.5)"; "(paid 1000000001)" ];
    Run.eq ~show (msgs (errs_of (v ty "(paid 1000000001)"))) [ "parse/bad-form: n must be between 1 and 1000000000" ];
    Run.eq ~show (msgs (errs_of (v ty "(paid 1000000000)"))) [];
    one_error "(type t opaque (shim \"int\") (paid))\n" "parse/bad-form" "attribute not allowed on this item";
    (* Quota.t in a paid signature is always the prelude's *)
    one_error ("(type Quota.t opaque (shim \"int\"))\n" ^ v ty "(paid)") "nli/paid-shape"
      "`chat` is declared `(paid n)`; Quota.t here must be the prelude's";
    (* without a paid item a file may name its own Quota.t *)
    Run.eq ~show (msgs (errs_of "(type Quota.t opaque (shim \"int\"))\n(val f : (-> Quota.t int) (shim \"Fun.id\"))\n")) []);

  Run.register "paid: attribute order" (fun () ->
    let order = "parse/bad-form: attributes out of order or repeated" in
    let v attrs = Printf.sprintf "(val chat : %s (shim \"Paid_stub.chat\") %s)\n" ty attrs in
    Run.eq ~show (msgs (errs_of (v "(paid 2) (catch string)"))) [ order ];
    Run.eq ~show (msgs (errs_of (v "(paid) (paid)"))) [ order ];
    Run.eq ~show (msgs (errs_of (Printf.sprintf "(val chat : %s (paid) (shim \"Paid_stub.chat\"))\n" ty))) [ order ]);

  (* a second declaration of a paid shim without (paid n) cannot bypass the wrapper *)
  Run.register "paid: conflict across files" (fun () ->
    let v name attrs = Printf.sprintf "(val %s : %s (shim \"Paid_stub.chat\")%s)\n" name ty attrs in
    let two a b = with_files [ ("a.nli", a); ("b.nli", b) ] "(import A (ocaml \"a.nli\"))\n(import B (ocaml \"b.nli\"))\n" in
    let conflict b_attr why =
      match errors (snd (two (v "chat" " (paid 3)") (v "free" b_attr))) with
      | [ d ] ->
          Run.eq ~show:Fun.id (d.code ^ ": " ^ d.message)
            (Printf.sprintf "nli/paid-conflict: `B.free` shims `Paid_stub.chat` %s, which `A.chat` declares `(paid 3)`; every declaration of one shim agrees" why);
          Run.eq ~show:Fun.id (Filename.basename d.primary.span.file) "b.nli"
      | ds -> failwith (show (msgs ds))
    in
    conflict "" "without `(paid n)`";
    (* nl names are clipped at 40 bytes, so a 25-byte name shows whole *)
    (match errors (snd (two (v "chat" " (paid 3)") (v "chat_completion_long_name" ""))) with
    | [ d ] -> contains d.message "`B.chat_completion_long_name` shims"
    | ds -> failwith (show (msgs ds)));
    conflict " (paid 2)" "with `(paid 2)`";
    (* both agree: clean *)
    Run.eq ~show (msgs (snd (two (v "chat" " (paid 3)") (v "free" " (paid 3)")))) [];
    (* unpaid first, paid second: refused at the paid one *)
    (match errors (snd (two (v "chat" "") (v "free" " (paid 3)"))) with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message
          "`B.free` shims `Paid_stub.chat` with `(paid 3)`, which `A.chat` declares without `(paid n)`; every declaration of one shim agrees"
    | ds -> failwith (show (msgs ds)));
    (* an unshimmed item's OCaml path is its module path: the same shim *)
    (match errors (snd (with_files [ ("a.nli", v "chat" " (paid 3)"); ("b.nli", "(val chat : " ^ ty ^ ")\n") ]
                          "(import A (ocaml \"a.nli\"))\n(import Paid_stub (ocaml \"b.nli\"))\n")) with
    | [ d ] -> Run.eq ~show:Fun.id d.code "nli/paid-conflict"
    | ds -> failwith (show (msgs ds)));
    (* the same file, two items *)
    match errors (snd (with_files [ ("paid.nli", v "chat" " (paid 3)" ^ v "free" "") ] imp)) with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message
          "`P.free` shims `Paid_stub.chat` without `(paid n)`, which `P.chat` declares `(paid 3)`; every declaration of one shim agrees";
        Run.eq ~show:string_of_int d.primary.span.start.line 2
    | ds -> failwith (show (msgs ds)));

  Run.register "paid: trust counts paid items" (fun () ->
    let d = Testlib.temp_dir "nl-paid-trust" "" in
    Out_channel.with_open_bin (Filename.concat d "paid.nli") (fun oc -> output_string oc stub);
    let file = Filename.concat d "t.nl" in
    let src = imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.chat ~quota:q \"x\"))\n" in
    let a = Nl.Driver.analyse ~file src in
    Run.eq ~show (msgs a.diags) [];
    Run.eq ~show:string_of_int a.trust.paid 3;
    contains (Nl.Diag.trust_text a.trust) "3 paid";
    contains (Yojson.Safe.to_string (Nl.Diag.trust_json a.trust)) "\"paid\":3";
    (* no paid item: the count is 0 and the summary unchanged *)
    let a = Nl.Driver.analyse ~file:"t.nl" "(fn f ((n : int)) : int n)\n" in
    Run.eq ~show:string_of_int a.trust.paid 0;
    Run.eq ~show:string_of_bool (has (Yojson.Safe.to_string (Nl.Diag.trust_json a.trust)) "paid") false);

  (* Lint.catch_producer keys on the shared predicate: a paid call's failure defaulted at module load *)
  Run.register "paid: a defaulted paid call at init is catch-discarded-at-init" (fun () ->
    let src =
      imp
      ^ "(val q0 : Quota.t (Quota.make ~limit:5))\n\
         (val boot : string (Result.value (P.chat ~quota:q0 \"x\") \"none\"))\n"
    in
    match with_files [ ("paid.nli", stub) ] src with
    | _, ds ->
        Run.eq ~show (msgs ds) [];
        Run.eq ~show
          (List.filter_map (fun (d : Nl.Diag.t) -> if d.code = "lint/catch-discarded-at-init" then Some d.message else None) ds)
          [ "a failure of `P.chat` at module load is defaulted; decide at startup, not silently" ]);

  (* a quota-only arrow is valid; its shim takes unit (nl's all-labelled-arrow convention) *)
  Run.register "paid: a quota-only arrow calls its shim on unit" (fun () ->
    let files = [ ("paid.nli", "(val tick : (-> (~quota : Quota.t) (result string string)) (shim \"Paid_stub.tick\") (paid 2))\n") ] in
    let wrap q = Printf.sprintf "match Nl_rt.Quota.spend %s 2 with Nl_rt.Quota.Spent -> Paid_stub.tick () | Nl_rt.Quota.Exhausted -> Error \"quota exhausted: P.tick\"" q in
    contains (emitted ~files (imp ^ "(fn f ((q : Quota.t)) : (result string string) (P.tick ~quota:q))\n")) (wrap "q");
    contains (emitted ~files (imp ^ "(val k : (-> (~quota : Quota.t) (result string string)) P.tick)\n")) ("fun ~quota -> " ^ wrap "quota"))
