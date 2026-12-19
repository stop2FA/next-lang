(* multi-segment import module names, [(import A.B (ocaml "ab.nli"))] (02 §3.1; 11 §6) *)
let show = String.concat ","
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let int32 = "(type t opaque)\n(val of_int : (-> int t))\n(val to_int : (-> t int))\n"
let int64 = "(type t opaque)\n(val of_int32 : (-> Stdlib.Int32.t t))\n(val to_string : (-> t string))\n"
let imp32 = "(import Stdlib.Int32 (ocaml \"int32.nli\"))\n"
let imp64 = "(import Stdlib.Int64 (ocaml \"int64.nli\"))\n"
let fn_s = "(fn s ((n : int)) : string (Stdlib.Int64.to_string (Stdlib.Int64.of_int32 (Stdlib.Int32.of_int n))))\n"

(* [src] checked as [t.nl] in a fresh directory holding the given (name, text) files *)
let with_files files src =
  let d = Testlib.temp_dir "nl-import" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src

let msgs ds = List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) (List.filter Nl.Diag.is_error ds)
let codes ds = List.map Nl.Diag.code (List.filter Nl.Diag.is_error ds)

let init () =
  Run.register "import: dotted names share a prefix, nli types cross-reference, full path emitted" (fun () ->
    match with_files [ ("int32.nli", int32); ("int64.nli", int64) ] (imp32 ^ imp64 ^ fn_s) with
    | Some f, [] -> (
        match Nl.Emit_file.file f with
        | Ok o -> contains o.ml "Stdlib.Int64.of_int32 (Stdlib.Int32.of_int n)"
        | Error _ -> failwith "emit")
    | _, ds -> failwith (show (codes ds)));

  Run.register "import: the order of imports does not matter (types resolve nominally)" (fun () ->
    match with_files [ ("int32.nli", int32); ("int64.nli", int64) ] (imp64 ^ imp32 ^ fn_s) with
    | _, [] -> ()
    | _, ds -> failwith (show (codes ds)));

  Run.register "import: a duplicate dotted import is parse/bad-form" (fun () ->
    let _, ds = with_files [ ("int32.nli", int32); ("int64.nli", int64) ] (imp32 ^ imp32) in
    Run.eq ~show (codes ds) [ "parse/bad-form" ]);

  Run.register "import: an .nli naming a module never imported is an error" (fun () ->
    let _, ds = with_files [ ("int64.nli", int64) ] (imp64 ^ "(fn s ((n : int)) : string (Stdlib.Int64.to_string (Stdlib.Int64.of_int32 n)))\n") in
    Run.eq ~show (msgs ds) [ "type/mismatch: expected Stdlib.Int32.t, found int" ]);

  let one ds msg = Run.eq ~show (msgs ds) [ "parse/bad-form: " ^ msg ] in
  let nlis = [ ("int32.nli", int32); ("int64.nli", int64) ] in
  let imp_ab = "(import Foo.Bar (ocaml \"int32.nli\"))\n" and imp_a = "(import Foo (ocaml \"int64.nli\"))\n" in
  let imp_abc = "(import Foo.Bar.Baz (ocaml \"int32.nli\"))\n" and imp_ab64 = "(import Foo.Bar (ocaml \"int64.nli\"))\n" in
  Run.register "import: a shorter path over an earlier import is an error (no clobbering)" (fun () ->
    one (snd (with_files nlis (imp_ab ^ imp_a))) "module `Foo` already holds the import `Foo.Bar`; import `Foo` first or under another name";
    one (snd (with_files nlis (imp_abc ^ imp_ab64))) "module `Foo.Bar` already holds the import `Foo.Bar.Baz`; import `Foo.Bar` first or under another name");

  Run.register "import: an import over a module defined in this file is an error, both orders" (fun () ->
    one (snd (with_files nlis ("(module Foo (fn f () : int 1))\n" ^ imp_ab))) "module `Foo` is defined in this file; import it under another name";
    one (snd (with_files nlis ("(module Foo (fn f () : int 1))\n" ^ imp_a))) "module `Foo` is defined in this file; import it under another name";
    one (snd (with_files nlis (imp_ab ^ "(module Foo (fn f () : int 1))\n"))) "module `Foo` is an imported module; rename one of them");

  Run.register "import: a longer path under an earlier import is an error under an import" (fun () ->
    match with_files nlis (imp_a ^ "(import Foo.Bar (ocaml \"int32.nli\"))\n") with
    | _, ds -> one ds "module `Foo` is itself an import and cannot also hold `Foo.Bar`; import one of them under another name");

  Run.register "import: (open) of a dotted import emits the full path" (fun () ->
    match with_files nlis (imp32 ^ imp64 ^ "(open Stdlib.Int64)\n(fn s ((n : int)) : string (to_string (of_int32 (Stdlib.Int32.of_int n))))\n") with
    | Some f, [] -> (
        match Nl.Emit_file.file f with
        | Ok o -> contains o.ml "Stdlib.Int64.to_string (Stdlib.Int64.of_int32 (Stdlib.Int32.of_int n))"
        | Error _ -> failwith "emit")
    | _, ds -> failwith (show (msgs ds)));

  (* the prelude is extended by editing the prelude, never by a user import *)
  Run.register "import: a prelude-rooted dotted import is refused" (fun () ->
    let refused src m rest =
      let _, ds = with_files [] src in
      one ds (Printf.sprintf "`%s` is a prelude module; import `%s` under another name" m rest);
      match List.filter Nl.Diag.is_error ds with
      | [ d ] -> Run.eq ~show (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) [ "import it under another name" ]
      | _ -> failwith "one diagnostic"
    in
    refused "(import Eio.Path (ocaml \"x.nli\"))\n" "Eio" "Path";
    refused "(import String.Sub (ocaml \"x.nli\"))\n" "String" "Sub";
    match with_files [ ("x.nli", int32) ] "(import Eio2.Path (ocaml \"x.nli\"))\n(fn g ((n : int)) : Eio2.Path.t (Eio2.Path.of_int n))\n" with
    | Some _, [] -> ()
    | _, ds -> failwith (show (msgs ds)));

  (* a type item's shim may be an applied type expression; a val's stays a
     plain path; every path of a type shim is checked against the forbidden heads *)
  Run.register "import: type_shim text rules and forbidden heads" (fun () ->
    let ok src = match Nl.Nli.parse ~file:"x.nli" src with Ok _ -> () | Error ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.message) ds)) in
    let bad src = match Nl.Nli.parse ~file:"x.nli" src with Ok _ -> failwith ("accepted: " ^ src) | Error _ -> () in
    ok "(type mgr opaque (shim \"Eio_unix.Process.mgr_ty Eio.Resource.t\"))\n";
    ok "(type r opaque (shim \"[ `A | `B ] Eio.Resource.t\"))\n";
    bad "(type q opaque (shim \"a \\\" b\"))\n";
    bad "(val f : (-> int int) (shim \"Foo.f x\"))\n";
    List.iter
      (fun (p, want) -> if Nl.Nli.forbidden_ocaml_path p <> want then failwith p)
      [ ("Nl_rt.x", true); ("int Atomic.t", true); ("Eio.Resource.t Nl_rt_eio.path", true); ("Eio_unix.Process.mgr_ty Eio.Resource.t", false); ("Stdlib.( + )", false); ("Nl_rt.( + )", true);
        (* OCaml allows blanks and comments around a path's dots *)
        ("int Domain.DLS.key", true); ("int Domain . DLS . key", true); ("int Domain\t.DLS .key", true);
        ("int Domain(* c *).DLS.key", true); ("int Atomic (**) . t", true); ("int list * Eio.Resource.t", false) ])

(* a prelude-qualified type name in a user .nli is the prelude's type, a refined alias
   (Decimal.cents) as its base type with its refinement, an opaque one (Instant.t) as the same nominal type *)
let money_nli = "(type r (record (price : Decimal.cents) (at : Instant.t)))\n"
let money_imp = "(import M (ocaml \"m.nli\"))\n(open M)\n"

let with_files_refined files src =
  let d = Testlib.temp_dir "nl-import" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  snd (Nl.Driver.check_source ~refine:true ~send:false ~file:(Filename.concat d "t.nl") src)

let init_prelude_types () =
  Run.register "import: a prelude alias and an opaque prelude type in a user .nli are the prelude's" (fun () ->
    let src =
      money_imp
      ^ "(fn mk ((s : string)) : (option M.r)\n\
        \  (match (Decimal.parse-cents? s) ((Some c) (Some {price c at (Instant.of-unix-seconds 0)})) (None None)))\n\
         (fn show-r ((r : M.r)) : string (^ (Decimal.to-string-cents (. r price)) (^ \" \" (Instant.to-string (. r at)))))\n"
    in
    Run.eq ~show (List.map Nl.Diag.code (with_files_refined [ ("m.nli", money_nli) ] src)) []);
  Run.register "import: the prelude alias keeps its refinement in a user .nli record" (fun () ->
    let src = money_imp ^ "(val bad : M.r {price -1 at (Instant.of-unix-seconds 0)})\n" in
    Run.eq ~show (List.map Nl.Diag.code (List.filter Nl.Diag.is_error (with_files_refined [ ("m.nli", money_nli) ] src))) [ "refine/violated" ])
