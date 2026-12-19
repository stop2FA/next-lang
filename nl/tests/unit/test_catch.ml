(* [(catch)] and [(catch string)] on .nli values *)
let show = String.concat ","
(* whitespace collapsed; ocamlformat's optional leading bar of a one-line match dropped *)
let flat s = Str.global_replace (Str.regexp_string "with | ") "with " (Str.global_replace (Str.regexp "[ \n]+") " " s)
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)

let queue = Run.read "nl/tests/unit/emit/module/queue.nli"
let imp = "(import Q (ocaml \"queue.nli\"))\n"

(* [src] checked as [t.nl] in a fresh directory holding the given (name, text) files *)
let with_files files src =
  let d = Testlib.temp_dir "nl-catch" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

let msgs ds = List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) (List.filter Nl.Diag.is_error ds)

(* the emitted OCaml of [src] over [queue.nli], whitespace collapsed *)
let emitted ?(files = [ ("queue.nli", queue) ]) src =
  match with_files files src with
  | Some f, [] -> ( match Nl.Emit_file.file f with Ok o -> flat o.ml | Error ds -> failwith (show (msgs ds)))
  | _, ds -> failwith (show (msgs ds))

let one_error ?(nli = queue) src msg = Run.eq ~show (msgs (snd (with_files [ ("queue.nli", nli) ] src))) [ "parse/bad-form: " ^ msg ]

let pop1 = "(fn pop1 ((q : (Q.t int))) : (option int) (Q.pop? q))\n"
let take1 = "(fn take1 ((q : (Q.t int))) : (result int string) (Q.take! q))\n"
let pops = "(fn pops ((qs : (list (Q.t int)))) : (list int) (List.filter_map Q.pop? qs))\n"

let init () =
  Run.register "catch: an option-result val parses and types" (fun () ->
    match with_files [ ("queue.nli", queue) ] (imp ^ pop1 ^ take1 ^ pops) with
    | Some _, [] -> ()
    | _, ds -> failwith (show (msgs ds)));

  Run.register "catch: full application wraps" (fun () ->
    let ml = emitted (imp ^ pop1 ^ take1) in
    contains ml "match Queue.pop q with v -> Some v | exception _ -> None";
    contains ml "match Queue.take q with v -> Ok v | exception e -> Error (Printexc.to_string e)");

  Run.register "catch: first-class use is eta-expanded" (fun () ->
    let ml = emitted (imp ^ pops) in
    contains ml "List.filter_map (fun arg1 -> match Queue.pop arg1 with v -> Some v | exception _ -> None) qs";
    (* bound to a name, then applied: the name holds the wrapped function *)
    let ml = emitted (imp ^ "(fn g ((q : (Q.t int))) : (option int) (let ((p Q.pop?)) (p q)))\n") in
    contains ml "fun arg1 -> match Queue.pop arg1 with v -> Some v | exception _ -> None";
    lacks ml "= Queue.pop in");

  Run.register "catch: a partial application binds its arguments once and is eta-expanded" (fun () ->
    let nli = "(val nth! : (-> (list a) int (result a string)) (shim \"List.nth\") (catch string))\n" in
    let ml = emitted ~files:[ ("lst.nli", nli) ] "(import L (ocaml \"lst.nli\"))\n(fn f ((xs : (list int))) : (list (result int string)) (List.map (L.nth! (List.rev xs)) [0 1]))\n" in
    contains ml "let arg1 = List.rev xs in fun arg2 -> match List.nth arg1 arg2 with v -> Ok v | exception e -> Error (Printexc.to_string e)");

  (* a non-trivial argument is bound before the match, so an abort,
     stack overflow or cancellation raised while computing it is not swallowed by the wrapper *)
  Run.register "catch: a full application evaluates its arguments outside the wrapper" (fun () ->
    let nli = "(val nth? : (-> (list a) int (option a)) (shim \"List.nth\") (catch))\n" in
    let ml = emitted ~files:[ ("lst.nli", nli) ] "(import L (ocaml \"lst.nli\"))\n(fn f ((xs : (list int))) : (option int) (L.nth? (List.rev xs) 0))\n" in
    contains ml "let arg1 = List.rev xs in match List.nth arg1 0 with v -> Some v | exception _ -> None";
    lacks ml "match List.nth (List.rev";
    (* a field of a variable is trivial: printed in place, nothing bound (a bounded cache) *)
    let ml = emitted (imp ^ "(type r (record (q : (Q.t int))))\n(fn p ((t : r)) : (option int) (Q.pop? (. t q)))\n") in
    contains ml "= match Queue.pop t.q with v -> Some v | exception _ -> None";
    lacks ml "let arg");

  Run.register "catch: labelled parameters print as ~l:x, an uncontracted compiler eta stays wrapped" (fun () ->
    let nli = "(val sub? : (-> string (~pos : int) (~len : int) (option string)) (shim \"StringLabels.sub\") (catch))\n" in
    let imp = "(import L (ocaml \"lst.nli\"))\n" in
    let emit src = emitted ~files:[ ("lst.nli", nli) ] (imp ^ src) in
    (* first-class: every parameter abstracted *)
    contains (emit "(val g : (-> string (~pos : int) (~len : int) (option string)) L.sub?)\n")
      "fun arg1 ~pos ~len -> match StringLabels.sub arg1 ~pos ~len with v -> Some v | exception _ -> None";
    (* a labelled prefix: the rest abstracted by catch_eta *)
    contains (emit "(fn h ((s : string)) : (-> (~len : int) (option string)) (L.sub? s ~pos:1))\n")
      "fun ~len -> match StringLabels.sub s ~pos:1 ~len with v -> Some v | exception _ -> None";
    (* a label skipped: Infer's eta lambda over [pos$] is not contracted back to an unwrapped partial call *)
    contains (emit "(fn h ((s : string)) : (-> (~pos : int) (option string)) (L.sub? s ~len:2))\n")
      "fun ~pos -> match StringLabels.sub s ~pos ~len:2 with v -> Some v | exception _ -> None");

  (* a (catch) wrapper around a higher-order value would also catch nl's own aborts
     (Nl_rt.Aborted, Stack_overflow, Eio.Cancel.Cancelled) raised in the callback *)
  Run.register "catch: refused on a value that takes a function" (fun () ->
    let msg n = Printf.sprintf "`%s` is declared `(catch)`; it cannot take a function (nl code inside it must be able to abort)" n in
    one_error ~nli:"(val find? : (-> (-> a bool) (list a) (option a)) (shim \"List.find\") (catch))\n" imp (msg "find?");
    one_error ~nli:"(val f? : (-> (tuple int (-> int int)) (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(val f? : (-> (~f : (-> a bool)) (list a) (option a)) (shim \"ListLabels.find\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(val f? : (-> (?k : (-> int int)) int (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(val f? : (-> (list (option (-> int int))) (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(val f? : (-> int (-> (-> int int) (option int))) (shim \"M.f\") (catch))\n" imp (msg "f?");
    (* a type of the same .nli whose definition holds an arrow *)
    one_error ~nli:"(type h (record (run : (-> int int))))\n(val f? : (-> h (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(type (w a) (| (W (list a))))\n(type h (| (H (w (-> int int)))))\n(val f? : (-> h (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    one_error ~nli:"(val f! : (-> (-> int int) int (result int string)) (shim \"M.f\") (catch string))\n" imp
      "`f!` is declared `(catch string)`; it cannot take a function (nl code inside it must be able to abort)";
    (* prelude types whose OCaml value holds a closure *)
    one_error ~nli:"(val first? : (-> (Seq.t a) (option a)) (shim \"Seq.uncons\") (catch))\n" imp (msg "first?");
    one_error ~nli:"(val f? : (-> (list (Gen.t int)) (option int)) (shim \"M.f\") (catch))\n" imp (msg "f?");
    (* an opaque type of the same .nli whose shim text is an arrow *)
    one_error ~nli:"(type cb opaque (shim \"unit -> int\"))\n(val run? : (-> cb (option int)) (shim \"Fun.id\") (catch))\n" imp (msg "run?");
    one_error ~nli:"(type cb opaque (shim \"unit -> int\"))\n(type h (record (c : cb)))\n(val run? : (-> h (option int)) (shim \"M.f\") (catch))\n" imp (msg "run?");
    (* not higher-order: a function in the result, a type without arrows *)
    let ok nli = match with_files [ ("queue.nli", nli) ] imp with _, [] -> () | _, ds -> failwith (show (msgs ds)) in
    ok "(val div? : (-> int (-> int (option int))) (shim \"Stdlib.( / )\") (catch))\n";
    ok "(val g? : (-> int (option (-> int int))) (shim \"M.g\") (catch))\n";
    ok "(type h (record (n : int)))\n(val f? : (-> h (list a) int (option a)) (shim \"M.f\") (catch))\n";
    ok "(type (q a) opaque (shim \"Queue.t\"))\n(type p opaque (shim \"int * int\"))\n(val f? : (-> (q p) (option int)) (shim \"M.f\") (catch))\n");

  (* a GADT constructor's argument types are walked (a .nli cannot declare a GADT in v0,
     so the walk is exercised on a constructed item) *)
  Run.register "catch: fn_types walks GADT constructor arguments" (fun () ->
    let id n = { Nl.Ast.name = n; mark = None; loc = Nl.Loc.dummy; ipath = [] } in
    let g args = { Nl.Ast.gname = id "G"; gargs = List.map (fun t -> (id "x", t)) args; gresult = Nl.Ast.TName ([], "e", []); gloc = Nl.Loc.dummy; gpath = [] } in
    let item args = Nl.Nli.NType { name = "e"; params = []; def = Some (Nl.Ast.Gadt [ g args ]); attrs = []; span = Nl.Loc.dummy; path = [] } in
    Run.eq ~show (Nl.Nli.fn_types [ item [ Nl.Ast.TArrow ([ (None, Nl.Ast.TName ([], "int", [])) ], Nl.Ast.TName ([], "int", [])) ] ]) [ "e" ];
    Run.eq ~show (Nl.Nli.fn_types [ item [ Nl.Ast.TName ([], "int", []) ] ]) []);

  (* the (catch) diagnostics, found after every item is read, come out in source order *)
  Run.register "catch: .nli diagnostics are in source order" (fun () ->
    let nli = "(val find? : (-> (-> a bool) (list a) (option a)) (shim \"List.find\") (catch))\n(val oops)\n" in
    let ds = match Nl.Nli.parse ~file:"q.nli" nli with Ok _ -> [] | Error ds -> ds in
    Run.eq ~show (msgs ds)
      [ "parse/bad-form: `find?` is declared `(catch)`; it cannot take a function (nl code inside it must be able to abort)";
        "parse/bad-form: malformed `val` item" ]);

  Run.register "catch: a dotted import is wrapped at its OCaml path" (fun () ->
    let ml = emitted (String.concat "" [ "(import Lib.Util (ocaml \"queue.nli\"))\n"; "(fn p ((q : (Lib.Util.t int))) : (option int) (Lib.Util.pop? q))\n" ]) in
    contains ml "match Queue.pop q with v -> Some v | exception _ -> None");

  Run.register "catch: result must be option" (fun () ->
    one_error ~nli:"(type (t a) opaque (shim \"Queue.t\"))\n(val pop : (-> (t a) a) (shim \"Queue.pop\") (catch))\n" imp
      "`pop` is declared `(catch)`; its result must be written `(option T)`";
    one_error ~nli:"(type (t a) opaque (shim \"Queue.t\"))\n(val take : (-> (t a) (option a)) (shim \"Queue.take\") (catch string))\n" imp
      "`take` is declared `(catch string)`; its result must be written `(result T string)`";
    one_error ~nli:"(type (t a) opaque (shim \"Queue.t\"))\n(val take : (-> (t a) (result a int)) (shim \"Queue.take\") (catch string))\n" imp
      "`take` is declared `(catch string)`; its result must be written `(result T string)`";
    one_error ~nli:"(val zero : (option int) (shim \"Stdlib.max_int\") (catch))\n" imp
      "`zero` is declared `(catch)`; it must be a function");

  Run.register "catch: pure conflict" (fun () ->
    one_error ~nli:"(type (t a) opaque (shim \"Queue.t\"))\n(val pop? : (-> (t a) (option a)) (shim \"Queue.pop\") (catch) (pure))\n" imp
      "a value that raises is not pure");

  Run.register "catch: attribute order and shape" (fun () ->
    let shape = "unknown or malformed .nli attribute" and order = "attributes out of order or repeated" in
    let t = "(type (t a) opaque (shim \"Queue.t\"))\n" in
    one_error ~nli:(t ^ "(val pop? : (-> (t a) (option a)) (catch) (shim \"Queue.pop\"))\n") imp order;
    one_error ~nli:(t ^ "(val pop? : (-> (t a) (option a)) (shim \"Queue.pop\") (partial) (catch))\n") imp order;
    one_error ~nli:(t ^ "(val pop? : (-> (t a) (option a)) (shim \"Queue.pop\") (catch int))\n") imp shape;
    one_error ~nli:"(type t opaque (shim \"Queue.t\") (catch))\n" imp "attribute not allowed on this item";
    match with_files [ ("queue.nli", t ^ "(val pop? : (-> (t a) (option a)) (shim \"Queue.pop\") (catch) (partial) (effect ambient))\n") ] imp with
    | _, [] -> ()
    | _, ds -> failwith (show (msgs ds)))

(* ---------- the .nli catch rows ---------- *)

(* the .nli's errors, "code: message", parsed alone *)
let nli_errs nli = match Nl.Nli.parse ~file:"r.nli" nli with Ok _ -> [] | Error ds -> msgs ds
let row_error nli code msg = Run.eq ~show (nli_errs nli) [ code ^ ": " ^ msg ]
let shape nli msg = row_error nli "nli/catch-shape" msg
let accepted nli = Run.eq ~show (nli_errs nli) []
let spec_msg r = "`(catch \xe2\x80\xa6)`: " ^ r

(* the specs of the first val's typed row: tag, path *)
let specs nli =
  match Nl.Nli.parse ~file:"r.nli" nli with
  | Ok items ->
      List.find_map
        (function
          | Nl.Nli.NVal { attrs; _ } -> (
              match Nl.Nli.catch_kind_of attrs with
              | Some (`Row ss) -> Some (List.map (fun (t, p, _) -> t ^ Option.fold ~none:"" ~some:(fun p -> "=" ^ p) p) ss)
              | _ -> None)
          | _ -> None)
        items
  | Error ds -> failwith (show (msgs ds))

let stat_row = "(result int (| Not_found (Unix_error string string string)))"

let init_rows () =
  Run.register "catch: typed-row specs parse (table tags, path tags, one spec)" (fun () ->
    Run.eq (specs (Printf.sprintf "(val stat? : (-> string %s) (shim \"Mylib.stat\") (catch Not_found Unix_error))\n" stat_row))
      (Some [ "Not_found"; "Unix_error" ]);
    Run.eq
      (specs "(type ast opaque (shim \"Mylib.ast\"))\n(val parse : (-> string (result ast (| (Parse_error string)))) (shim \"Mylib.parse\") (catch (Parse_error \"Mylib.Parse_error\")))\n")
      (Some [ "Parse_error=Mylib.Parse_error" ]);
    Run.eq (specs "(val get : (-> string (result string (| Not_found))) (shim \"Sys.getenv\") (catch Not_found))\n") (Some [ "Not_found" ]);
    (* (catch) and (catch string) keep their kinds *)
    (match Nl.Nli.parse ~file:"r.nli" "(val a? : (-> int (option int)) (shim \"M.a\") (catch))\n(val b : (-> int (result int string)) (shim \"M.b\") (catch string))\n" with
     | Ok [ NVal { attrs = [ _; Catch `Opt ]; _ }; NVal { attrs = [ _; Catch `Str ]; _ } ] -> ()
     | _ -> failwith "(catch) and (catch string) kinds");
    (* (catch int) stays an unknown attribute; a lowercase atom among 2+ specs is a malformed spec *)
    Run.eq ~show (nli_errs "(val f : (-> int (result int string)) (catch int))\n") [ "parse/bad-form: unknown or malformed .nli attribute" ]);

  Run.register "catch: typed rows are accepted in any written order" (fun () ->
    accepted (Printf.sprintf "(val stat? : (-> string %s) (shim \"Mylib.stat\") (catch Unix_error Not_found))\n" stat_row);
    accepted "(val f : (-> string (result int (| (Failure string) Not_found))) (shim \"int_of_string\") (catch Not_found Failure))\n";
    (* a refined Ok payload *)
    accepted "(val f : (-> string (result {n : int | (> n 0)} (| Not_found))) (shim \"M.f\") (catch Not_found))\n";
    (* path tags: base payloads, an opaque type of the file, several payloads, none *)
    accepted "(type ast opaque (shim \"Mylib.ast\"))\n(val p : (-> string (result int (| (E ast int) (F string bool) G))) (shim \"Mylib.p\") (catch (E \"Mylib.E\") (F \"Mylib.F\") (G \"Mylib.Sub.G\")))\n";
    (* a function, a Seq.t, an arrow-holding opaque type *)
    accepted "(val iter : (-> (-> int unit) (list int) (result unit (| Not_found))) (shim \"List.iter\") (catch Not_found))\n";
    accepted "(val first : (-> (Seq.t int) (result int (| Not_found End_of_file))) (shim \"M.first\") (catch Not_found End_of_file))\n";
    accepted "(type cb opaque (shim \"unit -> int\"))\n(val run : (-> cb (result int (| (Unix_error string string string)))) (shim \"M.run\") (catch Unix_error))\n";
    accepted "(val each : (-> (-> int unit) (result unit (| (Io string) (Fs_not_found string) Eio_timeout))) (shim \"M.each\") (catch Io Fs_not_found Eio_timeout))\n";
    accepted "(val each : (-> (-> int unit) (result unit (| (P int)))) (shim \"M.each\") (catch (P \"Mylib.P\")))\n");

  Run.register "catch: typed-row refusals, in order" (fun () ->
    (* 1. pure, before everything else *)
    shape "(val f : (-> string (option int)) (shim \"M.f\") (catch nope Not_found) (pure))\n" "a value that raises is not pure";
    (* 2. not a function, before a malformed spec *)
    shape "(val v : (result int (| Not_found)) (shim \"M.v\") (catch Not_found Nope))\n" "`v` has a catch row; it must be a function";
    (* 3. malformed specs, before the result *)
    let f specs = Printf.sprintf "(val f : (-> int (option int)) (shim \"M.f\") (catch %s))\n" specs in
    shape (f "int Not_found") (spec_msg "`int` is not a tag; a tag is capitalised");
    shape (f "Not_found \"x\"") (spec_msg "a spec is `Tag` or `(Tag \"Module.Exn\")`");
    shape (f "(Not_found)") (spec_msg "a spec is `Tag` or `(Tag \"Module.Exn\")`");
    shape (f "(P \"M.P\" int)") (spec_msg "a spec is `Tag` or `(Tag \"Module.Exn\")`");
    shape (f "Nope") (spec_msg "`Nope` is not a known exception; name it by path, `(Nope \"Module.Exn\")`");
    shape (f "Timeout") (spec_msg "`Timeout` is not a known exception; name it by path, `(Timeout \"Module.Exn\")`");
    shape (f "Not-found") (spec_msg "use `Not_found`");
    shape (f "Not_found Not_found") (spec_msg "`Not_found` is listed twice");
    (* a table tag on another exception's path: the tag must change *)
    shape (f "(Not_found \"Mylib.Not_found\")") (spec_msg "`Not_found` is the tag of `Stdlib.Not_found`; give `Mylib.Not_found` another tag");
    shape (f "(Io \"Mylib.Io\")") (spec_msg "`Io` is the tag of `Eio.Io`; give `Mylib.Io` another tag");
    shape (f "(Failure \"Mylib.Failure\")") (spec_msg "`Failure` is the tag of `Stdlib.Failure`; give `Mylib.Failure` another tag");
    (* a bad path before the tag *)
    shape (f "(Not_found \"garbage\")") (spec_msg "`garbage` is not a path `Module.Exn`");
    (* a table exception in any spelling, under any tag *)
    shape (f "(Nf \"Stdlib.Not_found\")") (spec_msg "`Stdlib.Not_found` is a known exception; use the known tag `Not_found`");
    shape (f "(F \"Stdlib.Failure\")") (spec_msg "`Stdlib.Failure` is a known exception; use the known tag `Failure`");
    shape (f "(Not_found \"Stdlib.Not_found\")") (spec_msg "`Stdlib.Not_found` is a known exception; use the known tag `Not_found`");
    shape (f "(T \"Yojson__Safe.Util.Type_error\")") (spec_msg "`Yojson__Safe.Util.Type_error` is a known exception; use the known tag `Type_error`");
    shape (f "(T \"Eio.Time.Timeout\")") (spec_msg "`Eio.Time.Timeout` is a known exception; use the known tag `Eio_timeout`");
    shape (f "(E \"Eio.Exn.Io\")") (spec_msg "`Eio.Exn.Io` is a known exception; use the known tag `Io`");
    shape (f "(U \"UnixLabels.Unix_error\")") (spec_msg "`UnixLabels.Unix_error` is a known exception; use the known tag `Unix_error`");
    shape (f "(Ue \"Unix.Unix_error\")") (spec_msg "`Unix.Unix_error` is a known exception; use the known tag `Unix_error`");
    shape (f "(E \"Eio.Io\")") (spec_msg "`Eio.Io` is a known exception; use the known tag `Io`");
    shape (f "(Parse-error \"A.B\") (Parse_error \"A.C\")") (spec_msg "`Parse-error` and `Parse_error` are one tag");
    shape (f "(A \"M.E\") (B \"M.E\")") (spec_msg "`M.E` is listed twice");
    (* a bare table tag and a dashed path tag *)
    shape (f "Not_found (Not-found \"M.X\")") (spec_msg "`Not_found` and `Not-found` are one tag");
    (* a spec that is no tag *)
    shape (f "\"x\"") (spec_msg "a spec is `Tag` or `(Tag \"Module.Exn\")`");
    shape (f "3") (spec_msg "a spec is `Tag` or `(Tag \"Module.Exn\")`");
    List.iter
      (fun p -> shape (f (Printf.sprintf "(P %S)" p)) (spec_msg (Printf.sprintf "`%s` is not a path `Module.Exn`" p)))
      [ "Parse_error"; "mylib.E"; "Mylib.e"; "Mylib. E"; "Mylib.E->x"; "" ];
    (* forbidden names, heads and last components *)
    List.iter (fun t -> shape (f t) (spec_msg (Printf.sprintf "`%s` must propagate; it cannot be caught" t)))
      [ "Stack_overflow"; "Out_of_memory"; "Match_failure"; "Assert_failure"; "Undefined_recursive_module"; "Exit"; "Break"; "Cancelled";
        "Aborted"; "Lock_order"; "Finally_raised"; "Multiple" ];
    List.iter
      (fun p -> shape (f (Printf.sprintf "(P %S)" p)) (spec_msg (Printf.sprintf "`%s` must propagate; it cannot be caught" p)))
      [ "Nl_rt.Aborted"; "Eio.Cancel.Cancelled"; "Sys.Break"; "Stdlib.Exit"; "Mylib.Cancelled"; "Mylib.Aborted"; "Mylib.Lock_order";
        "Mylib.Exit"; "Mylib.Break"; "Mylib.Stack_overflow"; "Mylib.Out_of_memory"; "Mylib.Match_failure"; "Mylib.Assert_failure";
        "Mylib.Undefined_recursive_module";
        (* exceptions wrapping another, an abort included *)
        "Fun.Finally_raised"; "Eio.Exn.Multiple"; "Eio__core__Exn.Multiple"; "Mylib.Finally_raised" ];
    (* under a forbidden module *)
    List.iter
      (fun p -> shape (f (Printf.sprintf "(P %S)" p)) (spec_msg (Printf.sprintf "`%s` is under a forbidden module; it cannot be caught" p)))
      [ "Nl_rt.Guard.X"; "Nl_rt_web.E"; "Nl_rt_eio.E"; "Eio.Cancel.E"; "Sys.E"; "Stdlib.E"; "Stdlib__Sys.E"; "Eio__core.Cancel.E";
        "Eio__core__Cancel.E"; "Eio.Exn.E"; "Fun.E"; "Domain.E"; "Obj.E"; "Atomic.E"; "Eio.Domain_manager.E";
        (* the regex shim heads are forbidden catch-row heads too *)
        "Re.Perl.Parse_error"; "Re__Perl.Parse_error"; "Nl_rt_regex.E"; "Str.E"; "Pcre.Error"; "Re_perl.E";
        (* the TLS heads and the client paths *)
        "Tls_eio.Tls_failure"; "Tls_eio.Tls_alert"; "Tls.Engine.E"; "X509.E"; "Ca_certs.E"; "Mirage_crypto_rng.Unseeded_generator";
        "Mirage_crypto_rng_unix.E"; "Nl_rt_https.E"; "Nl_rt_tls.E"; "Cohttp_eio.Client.E"; "Cohttp_lwt_unix.Client.E"; "Nl_rt_tds.Tds_tls.E";
        (* other TLS heads and Cohttp_async.Client *)
        "Ssl.Connection_error"; "Conduit_lwt_unix.E"; "Cohttp_async.Client.E";
        (* the raw SQL driver heads and the raw-text executor paths *)
        "Pgx.PostgreSQL_Error"; "Pgx_unix.E"; "Caqti_eio.E"; "Mysql.Error"; "Nl_rt_sql_io.E" ];
    (* a Stdlib-headed path that is fine without the head says so *)
    List.iter
      (fun p -> shape (f (Printf.sprintf "(P %S)" p)) (spec_msg (Printf.sprintf "`%s` names Stdlib; write it without `Stdlib`: `Queue.Empty`" p)))
      [ "Stdlib.Queue.Empty"; "Stdlib__Queue.Empty" ];
    (* the wrapping exceptions through an opaque [exn] payload *)
    shape "(type ex opaque (shim \"exn\"))\n(val run : (-> (-> unit unit) (result unit (| (F ex)))) (shim \"M.run\") (catch (F \"Fun.Finally_raised\")))\n"
      (spec_msg "`Fun.Finally_raised` must propagate; it cannot be caught");
    (* a user library whose name starts with Stdlib is not Stdlib *)
    accepted "(val g : (-> int (result int (| (P string)))) (shim \"M.g\") (catch (P \"StdlibExt.E\")))\n";
    (* 4. the result, compared as a set; the expected row printed sorted *)
    shape (f "Not_found") "`f` has a catch row; its result must be written `(result T (| Not_found))`";
    let g row specs = Printf.sprintf "(val g : (-> int (result int %s)) (shim \"M.g\") (catch %s))\n" row specs in
    shape (g "string" "Not_found") "`g` has a catch row; its result must be written `(result T (| Not_found))`";
    shape (g "(| (Failure int))" "Failure") "`g` has a catch row; its result must be written `(result T (| (Failure string)))`";
    shape (g "(| Not_found)" "Failure Not_found") "`g` has a catch row; its result must be written `(result T (| (Failure string) Not_found))`";
    shape (g "(| Not_found End_of_file)" "Not_found") "`g` has a catch row; its result must be written `(result T (| Not_found))`";
    shape (g "(| Not_found Not_found)" "Not_found") "`g` has a catch row; its result must be written `(result T (| Not_found))`";
    shape (g "(| (P int))" "(Q \"M.Q\")") "`g` has a catch row; its result must be written `(result T (| (Q \xe2\x80\xa6)))`";
    shape (g "(| (P (list int)))" "(P \"M.P\")") "`g` has a catch row; the payload `(list int)` of `P` must be a base type or an opaque type of this .nli";
    shape "(val g : (-> a (result int (| (P a)))) (shim \"M.g\") (catch (P \"M.P\")))\n"
      "`g` has a catch row; the payload `a` of `P` must be a base type or an opaque type of this .nli";
    shape ("(type r (record (n : int)))\n" ^ g "(| (P r))" "(P \"M.P\")")
      "`g` has a catch row; the payload `r` of `P` must be a base type or an opaque type of this .nli";
    (* the message is clipped to 160 bytes *)
    (match nli_errs (g "string" "Unix_error Fs_not_found Fs_permission_denied Fs_already_exists Net_connection_refused Net_connection_reset Executable_not_found") with
     | [ m ] ->
         let m = String.sub m (String.length "nli/catch-shape: ") (String.length m - String.length "nli/catch-shape: ") in
         if String.length m > 160 then failwith m;
         if not (has m "`g` has a catch row; its result must be written `(result T (| (Executable_not_found string)") then failwith m
     | ds -> failwith (show ds));
    (* 5. a refinement on the whole result *)
    shape "(val r : (-> int {x : (result int (| Not_found)) | true}) (shim \"M.r\") (catch Not_found))\n"
      "`r` has a catch row; refine the Ok payload, not the result";
    shape "(val r : (-> int (-> int {x : (result int (| Not_found)) | true})) (shim \"M.r\") (catch Not_found))\n"
      "`r` has a catch row; refine the Ok payload, not the result";
    (* 6. nli/catch-callback: the four tags nl code can raise, with an arrow-holding parameter *)
    let cb ?(pre = "") param row specs = Printf.sprintf "%s(val h : (-> %s int (result int (| %s))) (shim \"M.h\") (catch %s))\n" pre param row specs in
    List.iter
      (fun (row, spec) -> row_error (cb "(-> int int)" row spec) "nli/catch-callback" (Printf.sprintf "`h` takes a function; `%s` could come from nl code inside it" spec))
      [ ("(Failure string)", "Failure"); ("(Invalid_argument string)", "Invalid_argument"); ("Division_by_zero", "Division_by_zero");
        ("(Sys_error string)", "Sys_error") ];
    row_error (cb "(Seq.t int)" "Not_found (Failure string) (Sys_error string)" "Not_found Failure Sys_error") "nli/catch-callback"
      "`h` takes a function; `Failure`/`Sys_error` could come from nl code inside it";
    row_error (cb ~pre:"(type k opaque (shim \"int -> int\"))\n" "k" "Division_by_zero" "Division_by_zero") "nli/catch-callback"
      "`h` takes a function; `Division_by_zero` could come from nl code inside it";
    (* without a function parameter the four are fine; a function in the result is no parameter *)
    accepted (cb "int" "(Failure string) (Invalid_argument string) Division_by_zero (Sys_error string)" "Failure Invalid_argument Division_by_zero Sys_error");
    accepted "(val h : (-> int (result (-> int int) (| (Failure string)))) (shim \"M.h\") (catch Failure))\n";
    (* shape before callback *)
    shape (cb "(-> int int)" "Not_found" "Failure") "`h` has a catch row; its result must be written `(result T (| (Failure string)))`";
    (* the cross-step order: 1 before 2, 4 before 5, the payload before 5, 5 before 6 *)
    shape "(val v : (result int (| Not_found)) (shim \"M.v\") (catch Not_found) (pure))\n" "a value that raises is not pure";
    shape "(val r : (-> int {x : (result int (| End_of_file)) | true}) (shim \"M.r\") (catch Not_found))\n"
      "`r` has a catch row; its result must be written `(result T (| Not_found))`";
    shape "(val r : (-> int {x : (result int (| (P (list int)))) | true}) (shim \"M.r\") (catch (P \"M.P\")))\n"
      "`r` has a catch row; the payload `(list int)` of `P` must be a base type or an opaque type of this .nli";
    shape "(val r : (-> (-> int int) {x : (result int (| (Failure string))) | true}) (shim \"M.r\") (catch Failure))\n"
      "`r` has a catch row; refine the Ok payload, not the result";
    (* labelled, optional and tuple parameters and a file record holding an arrow are callbacks too *)
    List.iter
      (fun (pre, param) ->
        row_error (cb ~pre param "(Failure string)" "Failure") "nli/catch-callback" "`h` takes a function; `Failure` could come from nl code inside it";
        accepted (cb ~pre param "Not_found" "Not_found"))
      [ ("", "(~f : (-> int int))"); ("", "(?k : (-> int int))"); ("", "(tuple int (-> int int))");
        ("(type rr (record (run : (-> int int))))\n", "rr") ]);

  Run.register "catch: typed-row messages: exact sorted row, lengths, attribute order, source order" (fun () ->
    let g row specs = Printf.sprintf "(val g : (-> int (result int %s)) (shim \"M.g\") (catch %s))\n" row specs in
    shape (g "string" "Unix_error Not_found Failure Eio_timeout Json_error")
      "`g` has a catch row; its result must be written `(result T (| Eio_timeout (Failure string) (Json_error string) Not_found (Unix_error string string string)))`";
    (* a 40-character name, a 60-character path: every message stays within 160 bytes *)
    let long = String.make 40 'n' and path = "Mylib." ^ String.make 54 'E' in
    let one nli = match nli_errs nli with [ m ] -> m | ms -> failwith (show ms) in
    let within m = let m = String.sub m (String.index m ' ' + 1) (String.length m - String.index m ' ' - 1) in if String.length m > 160 then failwith m in
    List.iter
      (fun nli -> within (one nli))
      [ Printf.sprintf "(val %s : (-> int (result int (| (P string)))) (shim \"M.g\") (catch (Not_found %S)))\n" long path;
        Printf.sprintf "(val %s : (-> int (result int (| (P string)))) (shim \"M.g\") (catch (P \"Nl_rt.%s\")))\n" long (String.make 54 'E');
        Printf.sprintf "(val %s : (-> int (result int (| (%s (list int))))) (shim \"M.g\") (catch (%s %S)))\n" long (String.capitalize_ascii long)
          (String.capitalize_ascii long) path;
        Printf.sprintf "(val %s : (-> (-> int int) (result int (| (Failure string) (Invalid_argument string) Division_by_zero (Sys_error string)))) (shim \"M.g\") (catch Failure Invalid_argument Division_by_zero Sys_error))\n" long;
        Printf.sprintf "(val %s : (-> int (option int)) (shim \"M.g\") (catch %s))\n" long (String.capitalize_ascii long) ];
    (* attribute order and placement *)
    let order = "parse/bad-form: attributes out of order or repeated" in
    Run.eq ~show (nli_errs "(val f : (-> int (result int (| Not_found))) (shim \"M.f\") (catch) (catch Not_found))\n") [ order ];
    Run.eq ~show (nli_errs "(val f : (-> int (result int (| Not_found))) (catch Not_found) (shim \"M.f\"))\n") [ order ];
    Run.eq ~show (nli_errs "(type t opaque (shim \"int\") (catch Not_found))\n") [ "parse/bad-form: attribute not allowed on this item" ];
    (* two row items: their diagnostics in source order *)
    Run.eq ~show
      (nli_errs "(val b : (-> int (option int)) (shim \"M.b\") (catch Not_found))\n(val a : (-> (-> int int) (result int (| (Failure string)))) (shim \"M.a\") (catch Failure))\n")
      [ "nli/catch-shape: `b` has a catch row; its result must be written `(result T (| Not_found))`";
        "nli/catch-callback: `a` takes a function; `Failure` could come from nl code inside it" ];
    (* the third check points at the offending spec *)
    let src = g "(| Not_found)" "Not_found Nope" in
    match Nl.Nli.parse ~file:"r.nli" src with
    | Error [ d ] -> Run.eq (d.primary.span.start.off, d.primary.span.stop.off) (Str.search_forward (Str.regexp_string "Nope") src 0, Str.search_forward (Str.regexp_string "Nope") src 0 + 4)
    | _ -> failwith "one diagnostic");

  (* one exact arm per spec, never a
     wildcard; Stdlib arms qualified; the closed annotation always printed *)
  let rimp = "(import R (ocaml \"r.nli\"))\n" in
  let remit nli src = emitted ~files:[ ("r.nli", nli) ] (rimp ^ src) in
  let one_row row spec = remit (Printf.sprintf "(val f : (-> string (result int (| %s))) (shim \"M.f\") (catch %s))\n" row spec)
      (Printf.sprintf "(fn g ((s : string)) : (result int (| %s)) (R.f s))\n" row) in
  Run.register "catch: every table tag's arm, with the closed annotation" (fun () ->
    let covered = ref [] in
    List.iter
      (fun (row, spec, arm, ann) ->
        covered := spec :: !covered;
        let ml = one_row row spec in
        contains ml (Printf.sprintf "(match M.f s with v -> Ok v | exception %s : (_, [ %s ]) result)" arm ann);
        lacks ml "exception _";
        lacks ml "exception e ->")
      [ ("Not_found", "Not_found", "Stdlib.Not_found -> Error `Not_found", "`Not_found");
        ("(Failure string)", "Failure", "Stdlib.Failure s -> Error (`Failure s)", "`Failure of string");
        ("(Invalid_argument string)", "Invalid_argument", "Stdlib.Invalid_argument s -> Error (`Invalid_argument s)", "`Invalid_argument of string");
        ("(Sys_error string)", "Sys_error", "Stdlib.Sys_error s -> Error (`Sys_error s)", "`Sys_error of string");
        ("End_of_file", "End_of_file", "Stdlib.End_of_file -> Error `End_of_file", "`End_of_file");
        ("Division_by_zero", "Division_by_zero", "Stdlib.Division_by_zero -> Error `Division_by_zero", "`Division_by_zero");
        ("(Unix_error string string string)", "Unix_error", "Unix.Unix_error (e, f, a) -> Error (`Unix_error (Unix.error_message e, f, a))",
         "`Unix_error of string * string * string");
        ("(Json_error string)", "Json_error", "Yojson.Json_error s -> Error (`Json_error s)", "`Json_error of string");
        ("(Type_error string)", "Type_error", "Yojson.Safe.Util.Type_error (s, _) -> Error (`Type_error s)", "`Type_error of string");
        ("Eio_timeout", "Eio_timeout", "Eio.Time.Timeout -> Error `Eio_timeout", "`Eio_timeout");
        ("(Fs_not_found string)", "Fs_not_found", "(Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) as e) -> Error (`Fs_not_found (Printexc.to_string e))",
         "`Fs_not_found of string");
        ("(Fs_permission_denied string)", "Fs_permission_denied",
         "(Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) as e) -> Error (`Fs_permission_denied (Printexc.to_string e))", "`Fs_permission_denied of string");
        ("(Fs_already_exists string)", "Fs_already_exists",
         "(Eio.Io (Eio.Fs.E (Eio.Fs.Already_exists _), _) as e) -> Error (`Fs_already_exists (Printexc.to_string e))", "`Fs_already_exists of string");
        ("(Net_connection_refused string)", "Net_connection_refused",
         "(Eio.Io (Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused _)), _) as e) -> Error (`Net_connection_refused (Printexc.to_string e))",
         "`Net_connection_refused of string");
        ("(Net_connection_reset string)", "Net_connection_reset",
         "(Eio.Io (Eio.Net.E (Eio.Net.Connection_reset _), _) as e) -> Error (`Net_connection_reset (Printexc.to_string e))", "`Net_connection_reset of string");
        ("(Executable_not_found string)", "Executable_not_found",
         "Eio.Io (Eio.Process.E (Eio.Process.Executable_not_found m), _) -> Error (`Executable_not_found m)", "`Executable_not_found of string");
        ("(Io string)", "Io", "(Eio.Io _ as e) -> Error (`Io (Printexc.to_string e))", "`Io of string") ];
    (* a user module cannot capture the modules the arms name *)
    Run.eq (List.map Nl.Mlname.user_module [ "Unix"; "Yojson"; "Stdlib" ]) [ "Unix_"; "Yojson_"; "Stdlib_" ];
    (* the golden list covers the whole table, by tag name *)
    Run.eq ~show (List.sort compare !covered) (List.sort compare (List.map (fun (e : Nl.Catch_table.entry) -> e.tag) Nl.Catch_table.all)));

  Run.register "catch: an Eio row prints its sub-pattern arms before Io, in written order otherwise" (fun () ->
    let row = "(Io string) Not_found (Fs_not_found string) (Executable_not_found string)" in
    let ml = one_row row "Io Not_found Fs_not_found Executable_not_found" in
    contains ml
      "(match M.f s with v -> Ok v | exception Stdlib.Not_found -> Error `Not_found \
       | exception (Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) as e) -> Error (`Fs_not_found (Printexc.to_string e)) \
       | exception Eio.Io (Eio.Process.E (Eio.Process.Executable_not_found m), _) -> Error (`Executable_not_found m) \
       | exception (Eio.Io _ as e) -> Error (`Io (Printexc.to_string e)) \
       : ( _, [ `Executable_not_found of string | `Fs_not_found of string | `Io of string | `Not_found ] ) result)");

  Run.register "catch: path tags print their path, positional payloads, an opaque payload type" (fun () ->
    let nli =
      "(type ast opaque (shim \"Mylib.ast\"))\n\
       (val p : (-> string (result int (| (E ast int) (F string) G))) (shim \"Mylib.p\") (catch (E \"Mylib.E\") (F \"Mylib.F\") (G \"Mylib.Sub.G\")))\n"
    in
    let ml = remit nli "(fn g ((s : string)) : (result int (| (E R.ast int) (F string) G)) (R.p s))\n" in
    contains ml
      "(match Mylib.p s with v -> Ok v | exception Mylib.E (x1, x2) -> Error (`E (x1, x2)) | exception Mylib.F x1 -> Error (`F x1) \
       | exception Mylib.Sub.G -> Error `G : (_, [ `E of Mylib.ast * int | `F of string | `G ]) result)");

  Run.register "catch: a typed row keeps the binds and eta over a partial application" (fun () ->
    let nli = "(val nth : (-> (list int) int (result int (| (Failure string) (Invalid_argument string)))) (shim \"List.nth\") (catch Failure Invalid_argument))\n" in
    let arms = "with v -> Ok v | exception Stdlib.Failure s -> Error (`Failure s) | exception Stdlib.Invalid_argument s -> Error (`Invalid_argument s) \
                : (_, [ `Failure of string | `Invalid_argument of string ]) result)" in
    (* eta: the partial application is a lambda around the full, wrapped call *)
    let ml = remit nli "(fn f ((xs : (list int))) : (list (result int (| (Failure string) (Invalid_argument string)))) (List.map (R.nth (List.rev xs)) [0 1]))\n" in
    contains ml ("let arg1 = List.rev xs in fun arg2 -> (match List.nth arg1 arg2 " ^ arms);
    (* first-class *)
    let ml = remit nli "(fn f ((xss : (list (list int)))) : (list (result int (| (Failure string) (Invalid_argument string)))) (List.map (lambda ((xs : (list int))) ((let ((h R.nth)) h) xs 0)) xss))\n" in
    contains ml ("fun arg1 arg2 -> (match List.nth arg1 arg2 " ^ arms);
    (* a non-trivial argument is bound before the match *)
    let ml = remit nli "(fn f ((xs : (list int))) : (result int (| (Failure string) (Invalid_argument string))) (R.nth (List.rev xs) 0))\n" in
    contains ml ("let arg1 = List.rev xs in (match List.nth arg1 0 " ^ arms);
    lacks ml "match List.nth (List.rev";
    (* (catch) and (catch string) emit their own text, with no row annotation *)
    let ml = emitted (imp ^ pop1 ^ take1) in
    contains ml "match Queue.pop q with v -> Some v | exception _ -> None";
    lacks ml ": (_, [");

  (* project mode links each reached table tag's library (Eio's is nl_rt.eio); a path tag, an unreached
     item and a Stdlib tag add none *)
  Run.register "catch: a reached typed row adds its table tags' libraries" (fun () ->
    let nli =
      "(val a : (-> string (result unit (| (Unix_error string string string) (Json_error string)))) (shim \"M.a\") (catch Unix_error Json_error))\n\
       (val b : (-> string (result unit (| (Io string) Not_found))) (shim \"M.b\") (catch Io Not_found))\n\
       (val c : (-> string (result unit (| (P string)))) (shim \"Mylib.c\") (catch (P \"Mylib.P\")))\n"
    in
    let libs ?target src =
      match with_files [ ("r.nli", nli) ] (rimp ^ src) with
      | Some f, [] -> ( match Nl.Emit_file.findlib_requires ?target f with Ok l -> l | Error _ -> failwith "requires")
      | _, ds -> failwith (show (msgs ds))
    in
    let fa = "(fn fa ((s : string)) : bool (Result.is_ok (R.a s)))\n" and fb = "(fn fb ((s : string)) : bool (Result.is_ok (R.b s)))\n" in
    let fc = "(fn fc ((s : string)) : bool (Result.is_ok (R.c s)))\n" in
    Run.eq ~show (libs (fa ^ fb ^ fc)) [ "nl_rt.eio"; "unix"; "yojson" ];
    Run.eq ~show (libs fb) [ "nl_rt.eio" ];
    Run.eq ~show (libs fc) [];
    Run.eq ~show (libs "(fn f ((s : string)) : int 0)\n") [];
    (* under melange no table library is added, whatever the tags *)
    Run.eq ~show (libs ~target:Nl.Target.Melange (fa ^ fb)) []);

  (* a user module named Unix is renamed, so the arm's Unix.Unix_error keeps its meaning *)
  Run.register "catch: a user module Unix does not capture the row arm" (fun () ->
    let nli = "(val rm : (-> string (result unit (| (Unix_error string string string)))) (shim \"Unix.unlink\") (catch Unix_error))\n" in
    let ml = remit nli "(module Unix (fn f ((x : int)) : int x))\n(fn g ((p : string)) : (result unit (| (Unix_error string string string))) (R.rm p))\n" in
    contains ml "module Unix_ = struct";
    contains ml "exception Unix.Unix_error (e, f, a) -> Error (`Unix_error (Unix.error_message e, f, a))";
    lacks ml "module Unix =");

  Run.register "catch: typed rows load into Env with their row; Env.wrapped holds" (fun () ->
    let id n = { Nl.Ast.name = n; mark = None; loc = Nl.Loc.dummy; ipath = [] } in
    match Nl.Nli.parse ~file:"r.nli" (Printf.sprintf "(val stat? : (-> string %s) (shim \"Mylib.stat\") (catch Not_found Unix_error))\n(val plain : (-> int int) (shim \"M.p\"))\n" stat_row) with
    | Ok items -> (
        let m = Nl.Env.new_modenv () in
        Nl.Env.load_nli ~origin:(`Import "r.nli") ~modpath:[ "R" ] m items;
        let e = Nl.Env.empty_module ~parent:None [ "T" ] in
        Nl.Env.add_module e "R" m;
        let v n = match Nl.Env.lookup_value e (id n) [ "R" ] with Some v -> v | None -> failwith n in
        Run.eq (Nl.Env.wrapped (v "stat?")) true;
        Run.eq (Nl.Env.wrapped (v "plain")) false;
        match Nl.Env.catch_kind (v "stat?") with
        | Some (`Row [ ("Not_found", None, _); ("Unix_error", None, _) ]) -> ()
        | _ -> failwith "catch_kind")
    | Error ds -> failwith (show (msgs ds)));

  Run.register "catch: a typed-row value types and checks in a program" (fun () ->
    let nli = Printf.sprintf "(val stat? : (-> string %s) (shim \"Mylib.stat\") (catch Not_found Unix_error))\n" stat_row in
    let src =
      "(import R (ocaml \"r.nli\"))\n\
       (fn size ((p : string)) : int (match (R.stat? p) ((Ok n) n) ((Error Not_found) 0) ((Error (Unix_error _ _ _)) 1)))\n"
    in
    match with_files [ ("r.nli", nli) ] src with
    | Some _, [] -> ()
    | _, ds -> failwith (show (msgs ds)));

  (* a type named through a module is closure-holding when a prelude type holds an nl
     closure (an arrow alias, an opaque shim with an arrow, or the fixed list of opaque holders) and
     always when the module is not the prelude's; both the row narrowing and the callback check read it *)
  Run.register "catch: a qualified closure-holding parameter type is a callback" (fun () ->
    let cb param row specs = Printf.sprintf "(val h : (-> %s int (result int (| %s))) (shim \"M.h\") (catch %s))\n" param row specs in
    (* Web.handler reaches the hand-listed Web.request, so handing back a string needs the
       provenance audit too, as for Web.request below; the row is about the callback classification *)
    let audited param src =
      if String.length param >= 11 && (String.sub param 0 11 = "Web.handler" || (String.length param > 17 && String.sub param 0 17 = "(list Web.handler"))
      then Str.global_replace (Str.regexp_string "(catch Failure))\n") "(catch Failure) (audit \"the handler is nl code\"))\n" src
      else src
    in
    let refused param = row_error (audited param (cb param "(Failure string)" "Failure")) "nli/catch-callback" "`h` takes a function; `Failure` could come from nl code inside it" in
    List.iter refused
      [ "Web.handler"; "(Lazy.t int)"; "Other.cb"; "(Par.promise int)"; "(Route.t int int)"; "Route.arm"; "(Ui.program int int)"; "(Ui.node int)";
        "(Ui.attr int)"; "(Ui.sub int)"; "(Ui.fx int)"; "(Ui.Test.t int int)"; "(Eio.Flight.t int int int)"; "(Bounded.Cache.t int int)";
        "(list Web.handler)"; "(Other.M.t int)";
        (* records of codec closures, and the melange browser env (its listeners) *)
        "(Sql.query int int Sql.read)"; "(Mssql.query int int Sql.read)"; "(Route.params int)"; "(Route.param int)"; "Ui.env" ];
    row_error "(val f? : (-> Web.handler int (option int)) (shim \"M.f\") (catch))\n" "parse/bad-form"
      "`f?` is declared `(catch)`; it cannot take a function (nl code inside it must be able to abort)";
    accepted (cb "Web.handler" "Not_found" "Not_found");
    accepted (cb "Decimal.t" "(Failure string)" "Failure");
    (* Req.text into a string payload needs the provenance audit, not the callback refusal *)
    accepted "(val h : (-> Req.text int (result int (| (Failure string)))) (shim \"M.h\") (catch Failure) (audit \"the text is parsed\"))\n";
    (* Web.request is a hand-listed tainted opaque, so handing back a string needs the audit too *)
    accepted ("(val h : (-> Web.request int (result int (| (Failure string)))) (shim \"M.h\") (catch Failure) (audit \"the request is parsed\"))\n");
    (* the file's own dotted type is the file's, not a module's *)
    accepted ("(type Conn.t opaque (shim \"Mylib.conn\"))\n" ^ cb "Conn.t" "(Failure string)" "Failure"));

  (* an opaque payload whose OCaml type is exn could carry an abort *)
  Run.register "catch: a path tag's exn payload is refused" (fun () ->
    let g shim = Printf.sprintf "(type ex opaque (shim \"%s\"))\n(val g : (-> int (result int (| (W ex)))) (shim \"Mylib.g\") (catch (W \"Mylib.Wrap\")))\n" shim in
    List.iter (fun s -> shape (g s) "a payload of type exn could carry an abort") [ "exn"; "exn option"; "Printexc.t"; "Stdlib.Printexc.t" ];
    List.iter (fun s -> accepted (g s)) [ "Mylib.exnish"; "Mylib.t" ]);
  Run.register "catch: the prelude closure holders" (fun () ->
    (* the walk finds the arrow aliases (Web.handler, the Sql codecs); the fixed list adds the opaque holders *)
    Run.eq ~show (Lazy.force Nl.Nli.prelude_fn_types)
      [ "Bounded.Cache.t"; "Eio.Flight.t"; "Https.client"; "Lazy.t"; "Mssql.query"; "Par.promise"; "Route.arm"; "Route.param"; "Route.params"; "Route.t"; "Sql.conflicts";
        "Sql.params"; "Sql.query"; "Sql.rows"; "Ui.Test.t"; "Ui.attr"; "Ui.env"; "Ui.fx"; "Ui.node"; "Ui.program"; "Ui.sub"; "Web.handler" ]);
  (* a path tag's head module shadowed by a module this file defines (at any depth, so an
     opened one too) or opens is refused at the use; a renamed user module (Unix_) shadows nothing *)
  Run.register "catch: a path tag shadowed by a module of the file" (fun () ->
    let nli =
      "(val pop : (-> int (result int (| E))) (shim \"Mylib.pop\") (catch (E \"Queue.Empty\")))\n\
       (val rm : (-> int (result int (| (U string)))) (shim \"Mylib.rm\") (catch (U \"Unix.Foo\")))\n"
    in
    let use = "(fn g ((n : int)) : bool (Result.is_ok (R.pop n)))\n" in
    let got src = msgs (snd (with_files [ ("r.nli", nli) ] ("(import R (ocaml \"r.nli\"))\n" ^ src))) in
    let shadow = [ "nli/catch-shape: `Queue` is shadowed by a module of this file" ] in
    Run.eq ~show (got ("(module Queue (fn f ((x : int)) : int x))\n" ^ use)) shadow;
    Run.eq ~show (got ("(module M (module Queue (fn f ((x : int)) : int x)))\n(open M)\n" ^ use)) shadow;
    (* a functor parameter named like the head *)
    Run.eq ~show (got ("(sig S (type t))\n(functor F ((Queue : S)) (fn g ((n : int)) : bool (Result.is_ok (R.pop n))))\n")) shadow;
    Run.eq ~show (got use) [];
    Run.eq ~show (got ("(module Unix (fn f ((x : int)) : int x))\n(fn h ((n : int)) : bool (Result.is_ok (R.rm n)))\n")) []);
  (* every prelude opaque type is classified, a closure holder or not; the fixed list is kept
     by hand, so a new opaque type fails here until it is put on one side *)
  Run.register "catch: the prelude opaque types are classified" (fun () ->
    let opaque =
      List.concat_map
        (fun (m, src) ->
          let r = Nl.Reader.read_string ~file:"p.nli" src in
          List.filter_map
            (fun (t : Nl.Sexp.top) ->
              match Nl.Nli.item t.form with
              | Ok (Nl.Nli.NType { name; def = None; _ }) -> Some (if m = "" then name else m ^ "." ^ name)
              | _ -> None)
            r.tops)
        Nl.Nli.prelude_files
    in
    let holders = Lazy.force Nl.Nli.prelude_fn_types in
    let rest = List.sort_uniq String.compare (List.filter (fun n -> not (List.mem n holders)) opaque) in
    (* checked by reading the runtime; Seq.t and Gen.t are closures, special-cased in has_arrow *)
    let clean =
      [ "Bounded.Queue.t"; "Bounded.stamp"; "Buffer.t"; "Date.t"; "Datetime.t"; "Deploy.dev"; "Deploy.prod"; "Deploy.settings"; "Deploy.staging";
        "Deploy.table"; "Deploy.test"; "Digest.t"; "Duration.t"; "Eio.Disk.t"; "Eio.Mono.stamp"; "Eio.buf-read"; "Eio.clock"; "Eio.env"; "Eio.flow"; "Eio.mgr";
        "Eio.mono"; "Eio.net"; "Eio.path"; "Eio.sem"; "Eio.sink"; "Eio.socket"; "Eio.source"; "Eio.sw"; "Format.formatter"; "Gen.t"; "Hashtbl.t";
        "Html.t"; "Https.origin"; "Https.request"; "Https.response"; "Https.trust"; "Idem.key"; "Instant.t"; "Mssql.config"; "Mssql.conn"; "Mssql.pool"; "Par.pool"; "Quota.t"; "Regex.match"; "Regex.t"; "Req.json"; "Req.json-out"; "Req.text";
        "Route.field"; "Secret.t"; "Seq.t"; "Sql.config"; "Sql.conn"; "Sql.pool"; "Sql.read"; "Sql.ro"; "Sql.row"; "Sql.rw"; "Sql.value"; "Sql.write";
        "Stream.t"; "Tz.local"; "Tz.t"; "Tz.utc"; "Tz.zoned"; "Ui.form"; "Ui.now"; "Ui.request"; "Ui.response"; "Url.t"; "Web.request"; "Web.response";
        (* Https.trust is a list of decoded X509 certificates, Yojson.Basic.t a plain tree *)
        "Yojson.Basic.t"; "Yojson.Safe.t" ]
    in
    Run.eq ~show rest clean)
