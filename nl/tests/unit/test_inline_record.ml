(* inline record constructors. [(Name (record (f : t)+))] is a
   constructor's only payload; it is built as [(Name {f e ..})] and matched as [(Name {f ..})] or
   [(Name _)]; any other use making the payload a value is type/inline-record. Emitted as
   [Name of { f : t; .. }], [Name { f = e; .. }] and [Name { f; .. }]. *)
open Nl.Ast

let prog s = Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" s).tops
let show = String.concat ","
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let outcome =
  "(type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string)))\n"

let show_fn =
  "(fn show ((o : outcome)) : string (match o ((Output s) s) ((Rejected {stdout stderr}) (String.concat \"\" [stdout stderr])) ((Unavailable p) p)))\n"

let diags src = Testlib.diags src
let codes src = Testlib.codes src

(* exactly one diagnostic, of [code] *)
let one code src =
  match diags src with
  | [ d ] ->
      Run.eq ~show:Fun.id d.code code;
      d
  | ds -> failwith (Printf.sprintf "%s\nexpected one %s, got: %s" src code (show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds)))

let fix_titles (d : Nl.Diag.t) = String.concat "\n" (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes)

let bad_form src msg =
  let d = one "parse/bad-form" src in
  Run.eq ~show:Fun.id d.message msg

let only_payload = "an inline record is a constructor's only payload"
let plain_field = "an inline record field is a plain field: no `mutable`, no refinement"
let no_derive = "`derive` does not support inline record constructors"
let no_nli = "an inline record constructor is not allowed in a `.nli` type item"

let emit s =
  match Nl.Emit_file.file (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o
  | Error ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds))

let init () =
  Run.register "inline record: parses in type and sig" (fun () ->
    (match prog outcome with
    | [ { t = Type [ { tdef = Variant (cs, [ ("Rejected", [ f1; f2 ]) ]); _ } ]; _ } ], [] ->
        Run.eq ~show (List.map fst cs) [ "Output"; "Rejected"; "Unavailable" ];
        Run.eq ~show [ f1.fname.name; f2.fname.name ] [ "stdout"; "stderr" ];
        (* the constructor's argument types are its fields' types, in order *)
        Run.eq ~show (List.map ty_text (List.assoc "Rejected" cs)) [ "string"; "string" ]
    | _, ds -> failwith ("shape: " ^ show (List.map Nl.Diag.code ds)));
    match prog ("(sig M (type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))))) (val f : (-> int outcome)))") with
    | [ { t = Sig { items = [ SType (_, [], Some (Variant (_, [ ("Rejected", [ _; _ ]) ])), _); _ ]; _ }; _ } ], [] -> ()
    | _, ds -> failwith ("sig shape: " ^ show (List.map Nl.Diag.code ds)));

  Run.register "inline record: construction and pattern type-check" (fun () ->
    Run.eq ~show (codes (outcome ^ show_fn ^ "(val r : outcome (Rejected {stdout \"a\" stderr \"b\"}))\n")) [];
    (* fields in any order; a subset in a pattern; the wildcard payload *)
    Run.eq ~show (codes (outcome ^ "(val r : outcome (Rejected {stderr \"b\" stdout \"a\"}))\n")) [];
    Run.eq ~show
      (codes (outcome ^ "(fn f ((o : outcome)) : string (match o ((Rejected {stderr}) stderr) (_ \"\")))\n"))
      [];
    Run.eq ~show (codes (outcome ^ "(fn g ((o : outcome)) : bool (match o ((Rejected _) true) (_ false)))\n")) [];
    (* a field has its declared type *)
    Run.eq ~show (codes (outcome ^ "(fn h ((o : outcome)) : int (match o ((Rejected {stdout}) stdout) (_ 0)))\n")) [ "type/mismatch" ];
    Run.eq ~show (codes (outcome ^ "(val r : outcome (Rejected {stdout 1 stderr \"b\"}))\n")) [ "type/mismatch" ];
    (* a record type with the same field names: each form keeps its own fields *)
    Run.eq ~show
      (codes
         (outcome ^ "(type pair (record (stdout : string) (stderr : int)))\n(val p : pair {stdout \"a\" stderr 1})\n(val r : outcome (Rejected {stdout \"a\" stderr \"b\"}))\n(fn f ((o : outcome)) : string (match o ((Rejected {stderr}) stderr) (_ \"\")))\n"))
      [];
    (* a parameterised type: the fields instantiate with the type *)
    Run.eq ~show
      (codes
         "(type (box a) (| (Box (record (item : a) (n : int))) Empty))\n(fn get ((b : (box string))) : string (match b ((Box {item}) item) (Empty \"\")))\n(val b : (box string) (Box {item \"x\" n 1}))\n")
      []);

  Run.register "inline record: payload as a value is refused" (fun () ->
    let hint = "(Rejected {stdout stderr})" in
    let refused src =
      let d = one "type/inline-record" src in
      contains (fix_titles d) hint
    in
    (* bound as a value in a pattern, built from a record variable *)
    refused (outcome ^ "(fn f ((o : outcome)) : string (match o ((Rejected r) \"\") (_ \"\")))\n");
    refused (outcome ^ "(type pair (record (stdout : string) (stderr : string)))\n(fn f ((r : pair)) : outcome (Rejected r))\n");
    refused (outcome ^ "(fn f ((s : string)) : outcome (Rejected s))\n");
    (* a with-update under the constructor *)
    refused
      (outcome ^ "(type pair (record (stdout : string) (stderr : string)))\n(fn f ((r : pair)) : outcome (Rejected {r with stdout \"x\"}))\n");
    (* an as-pattern and a tuple pattern under the constructor *)
    refused (outcome ^ "(fn f ((o : outcome)) : string (match o ((Rejected (as {stdout} r)) stdout) (_ \"\")))\n");
    (* the hint spells the type's own fields (a constructor pattern in a let is total/refutable-let) *)
    let d = one "type/inline-record" "(type one (| (One (record (a : int))) Two))\n(fn f ((o : one)) : int (match o ((One x) 0) (Two 1)))\n" in
    contains (fix_titles d) "(One {a})");

  Run.register "inline record: restrictions" (fun () ->
    bad_form "(type t (| (A int (record (x : int)))))\n" only_payload;
    bad_form "(type t (| (A (record (x : int)) int)))\n" only_payload;
    bad_form "(type t (| (A (record (mutable x : int)))))\n" plain_field;
    bad_form "(type t (| (A (record (x : {n : int | (>= n 0)})))))\n" plain_field;
    bad_form "(type t (| (A (record (x : int)))) (derive show))\n" no_derive;
    bad_form "(sig M (type t (| (A (record (x : int)))) (derive show)))\n(type t (| (A (record (x : int)))))\n" no_derive;
    (match Nl.Nli.parse ~file:"m.nli" "(type t (| (A (record (x : int)))))" with
    | Error [ d ] ->
        Run.eq ~show:Fun.id d.code "parse/bad-form";
        Run.eq ~show:Fun.id d.message no_nli
    | _ -> failwith ".nli: expected one diagnostic");
    let d = one "parse/bad-form" "(type t (gadt (A ((r : (record (x : int)))) t)))\n" in
    Run.eq ~show:Fun.id d.message "an inline record is not allowed in a `gadt` constructor");

  Run.register "inline record: missing/extra field" (fun () ->
    let d = one "type/missing-field" (outcome ^ "(val r : outcome (Rejected {stdout \"a\"}))\n") in
    contains d.message "stderr";
    let d = one "type/missing-field" (outcome ^ "(val r : outcome (Rejected {stdout \"a\" stderr \"b\" extra 1}))\n") in
    contains d.message "extra";
    let d = one "type/missing-field" (outcome ^ "(fn f ((o : outcome)) : string (match o ((Rejected {nope}) \"\") (_ \"\")))\n") in
    contains d.message "nope";
    ignore (one "type/missing-field" (outcome ^ "(val r : outcome (Rejected {stdout \"a\" stdout \"b\" stderr \"c\"}))\n")));

  Run.register "inline record: exhaustiveness" (fun () ->
    Run.eq ~show
      (codes (outcome ^ "(fn f ((o : outcome)) : int (match o ((Output _) 1) ((Rejected _) 2) ((Unavailable _) 3)))\n"))
      [];
    Run.eq ~show
      (codes (outcome ^ "(fn f ((o : outcome)) : int (match o ((Output _) 1) ((Rejected {stdout}) 2) ((Unavailable _) 3)))\n"))
      [];
    let d = one "total/nonexhaustive" (outcome ^ "(fn f ((o : outcome)) : int (match o ((Output _) 1) ((Unavailable _) 3)))\n") in
    Run.eq ~show d.missing [ "(Rejected _)" ];
    (* the machine fix inserts an arm that checks *)
    contains (String.concat "\n" (List.concat_map (fun (f : Nl.Diag.fix) -> List.filter_map (function Nl.Diag.Insert_after { insert_after; _ } -> Some insert_after | _ -> None) f.edits) d.fixes)) "((Rejected _) (todo \"Rejected\"))";
    (* a later wildcard arm after the record arm is redundant *)
    Run.eq ~show
      (codes (outcome ^ "(fn f ((o : outcome)) : int (match o ((Rejected {stdout}) 2) ((Rejected _) 3) (_ 1)))\n"))
      [ "total/redundant-arm" ]);

  Run.register "inline record: emission" (fun () ->
    let src =
      "(sig T (type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string))) (val show : (-> outcome string)) (val r : outcome) (val q : (-> string outcome)))\n"
      ^ outcome ^ show_fn ^ "(val r : outcome (Rejected {stdout \"a\" stderr \"b\"}))\n"
      ^ "(fn k ((s : string)) : string s)\n"
      ^ "(fn q ((s : string)) : outcome (Rejected {stderr (k s) stdout (k \"y\")}))\n"
      ^ "(fn w ((o : outcome)) : string (match o ((Rejected {stderr}) stderr) (_ \"\")))\n"
      ^ "(fn v ((o : outcome)) : bool (match o ((Rejected _) true) (_ false)))\n"
    in
    let o = emit src in
    contains o.ml "| Rejected of { stdout : string; stderr : string }";
    contains o.ml "Rejected { stdout = \"a\"; stderr = \"b\" }";
    contains o.ml "Rejected { stdout; stderr }";
    contains o.ml "Rejected { stderr; _ }";
    contains o.ml "Rejected _";
    (* written order is evaluation order: the operands are bound in it, then the record *)
    contains o.ml "Rejected { stderr = t1; stdout = t2 }";
    let mli = Option.get o.mli in
    contains mli "| Rejected of { stdout : string; stderr : string }")
