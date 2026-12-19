(* the .nli audit rule, Obj forbidden, trust.provenance, nl audit --provenance. *)

let tmp files =
  let d = Testlib.temp_dir "nl-prov" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  d

let codes ds = List.map (fun (d : Nl.Diag.t) -> d.code) (List.filter Nl.Diag.is_error ds)

(* [nli] imported as [X] by an otherwise empty [t.nl] *)
let with_nli nli = snd (Testlib.run ~send:false ~file:(Filename.concat (tmp [ ("x.nli", nli) ]) "t.nl") "(import X (ocaml \"x.nli\"))\n")

let refused nli = Run.eq ~show:(String.concat ",") (codes (with_nli nli)) [ "nli/provenance-audit" ]
let clean nli = Run.eq ~show:(String.concat ",") (codes (with_nli nli)) []

let program =
  "(import X (ocaml \"x.nli\"))\n\
   (fn a ((t : Req.text)) : string (Req.unchecked t))\n\
   (fn b ((t : Req.text)) : string (Req.unchecked t))\n\
   (fn c ((s : string)) : Html.t (Html.raw s))\n\
   (fn d ((s : Secret.t)) : string (Secret.reveal s))\n\
   (fn e ((t : Req.text)) : string (^ (X.f t) (X.f t)))\n\
   (fn g ((n : int)) : int (X.g n))\n"

let setup () =
  (* [g]'s audit is no provenance shape, so it is not counted *)
  let d = tmp [ ("x.nli", "(val f : (-> Req.text string) (audit \"trusted\"))\n(val g : (-> int int) (audit \"trusted\"))\n"); ("t.nl", program) ] in
  Filename.concat d "t.nl"

let init () =
  Run.register "nli: provenance refused shapes" (fun () ->
    refused "(val f : (-> Req.text string))";
    refused "(val f : (-> Req.text int string))";
    refused "(val f : (-> (-> string a) Req.text a))";
    refused "(type ext (| (Ext string)))\n(val f : (-> Req.text (option ext)))";
    refused "(type ext (| (Ext string)))\n(type w (record (e : ext)))\n(val f : (-> Req.text w))";
    refused "(val f : (-> Secret.t string))";
    refused "(val f : (-> Req.text (result int string)))";
    refused "(val page : Html.t)";
    refused "(val f : (-> int Html.t))";
    refused "(val f : (-> Req.text Url.t))";
    refused "(type page (record (h : Html.t)))\n(val f : (-> int page))";
    refused "(val f : (-> string (list Html.t)))";
    (* sendable arrows, nested arrows and string-like values reached through containers or records *)
    refused "(val f : (sendable (-> Req.text string)))";
    refused "(val f : (-> unit (-> Req.text string)))";
    refused "(val f : (-> (option (-> string unit)) Req.text unit))";
    refused "(val f : (-> (list Req.text) string))";
    refused "(val f : (-> (-> Html.t unit) unit))";
    refused "(type cb (record (k : (-> string unit))))\n(val f : (-> cb Req.text unit))";
    refused "(type h (record (k : (-> Html.t unit))))\n(val f : (-> h unit))";
    refused "(val f : (-> Req.text (list string) (option string)))";
    (* every arrow subterm *)
    refused "(val f : (-> unit (option (-> Req.text string))))";
    refused "(type h (record (f : (-> Req.text string))))\n(val mk : (-> unit h))";
    refused "(val f : (-> unit (-> unit (-> Secret.t string))))";
    (* a secret must not become request text either *)
    refused "(val f : (-> Secret.t Req.text))";
    refused "(val f : (-> Secret.t (option Req.text)))";
    refused "(val f : (-> (-> Req.text unit) Secret.t unit))";
    (* the string-like set and writable out-parameters *)
    refused "(val f : (-> Req.text Yojson.Safe.t))";
    refused "(val f : (-> Req.text Yojson.Safe.view))";
    (* the Basic tree is string-like as Safe is *)
    refused "(val f : (-> Req.text Yojson.Basic.t))";
    refused "(val f : (-> Req.text Yojson.Basic.view))";
    refused "(val f : (-> Req.text Sexp.t))";
    refused "(val f : (-> Req.text (list char)))";
    refused "(val f : (-> Req.text Buffer.t unit))";
    refused "(val f : (-> Buffer.t Req.text unit))";
    refused "(val f : (-> Req.text Format.formatter unit))";
    refused "(val f : (-> Format.formatter Req.text unit))";
    refused "(val f : (-> Req.text (ref string) unit))";
    refused "(val f : (-> Req.text (Hashtbl.t string string) unit))";
    refused "(val f : (-> (Hashtbl.t int string) Req.text unit))";
    refused "(val f : (-> Req.text (array (list string)) unit))";
    refused "(val f : (-> Req.text (list (ref string)) unit))";
    refused "(type cell (record (mutable v : string)))\n(val f : (-> Req.text cell unit))";
    refused "(type b (record (buf : Buffer.t)))\n(val f : (-> Req.text b unit))";
    refused "(val f : (-> Secret.t (ref Req.text) unit))";
    (* the per-file tainted-opaque fixpoint, and an opaque conversion witness *)
    refused "(type t opaque)\n(val mk : (-> Req.text t))\n(val get : (-> t string))";
    refused "(type t opaque)\n(val get : (-> t string))\n(val mk : (-> Req.text (option t)))";
    refused "(type t opaque)\n(type u opaque)\n(val mk : (-> Req.text t))\n(val step : (-> t u))\n(val get : (-> u string))";
    refused "(type (w a) opaque)\n(val k : (w Req.text))\n(val get : (-> (w a) string))";
    refused "(type (w a b) opaque)\n(val k : (w Req.text string))\n(val cast : (-> (w a b) a b))";
    refused "(type t opaque)\n(val mk : (-> Secret.t t))\n(val get : (-> t Req.text))");
  Run.register "nli: provenance honest shapes" (fun () ->
    clean "(val f : (-> Req.text Req.text))";
    clean "(type t opaque)\n(val f : (-> Req.text t))";
    clean "(type t opaque)\n(val g : (-> t Req.text))";
    clean "(val f : (-> Req.text unit))";
    clean "(type headers opaque)\n(val f : (-> Secret.t headers))";
    clean "(val f : (-> Req.text string bool))";
    clean "(val f : (-> string Req.text bool))";
    clean "(val f : (-> Req.text (list string) bool))";
    clean "(type t opaque)\n(val f : (-> (~request : t) string Req.text (option (tuple t t))))";
    clean "(val f : (-> (?context : Req.text) a (-> unit a) a))";
    clean "(val f : (sendable (-> Req.text Req.text)))";
    clean "(val f : (-> unit (option (-> Req.text Req.text))))";
    clean "(val f : (-> unit (-> string string)))";
    clean "(val f : (-> Req.text (list Req.text)))";
    clean "(val f : (-> string string))";
    clean "(val f : (-> Html.t string))";
    clean "(val f : (-> Req.text string) (audit \"reviewed\"))";
    clean "(val page : Html.t (audit \"static template\"))";
    (* immutable string-likes in a direct parameter stay honest *)
    clean "(val f : (-> Secret.t Req.text bool))";
    clean "(val f : (-> Req.text Yojson.Safe.t bool))";
    clean "(val f : (-> Req.text Yojson.Basic.t bool))";
    clean "(val f : (-> (list char) Req.text bool))";
    clean "(val f : (-> Req.text (option (tuple string Sexp.t)) bool))";
    clean "(type r (record (s : string)))\n(val f : (-> Req.text r bool))";
    clean "(val f : (-> Req.text (ref int) unit))";
    (* an opaque built from Req.text back to Req.text, or an untainted opaque to string *)
    clean "(type t opaque)\n(val mk : (-> Req.text t))\n(val get : (-> t Req.text))";
    clean "(type t opaque)\n(type u opaque)\n(val mk : (-> Req.text t))\n(val name : (-> u string))";
    clean "(type t opaque)\n(val mk : (-> Req.text t))\n(val get : (-> t string) (audit \"returns the scheme, a fixed alphabet\"))";
    clean "(val f : (-> Req.text (option ext)) (audit \"r\"))\n(type ext (| (Ext string)))");
  Run.register "nli: laundering clauses (d)/(e)" (fun () ->
    let shapes =
      [ "(val launder : (-> a b))";
        "(type (box a) opaque)\n(val f : (-> (box a) b))";
        "(val f : (-> Req.text a))";
        "(val f : (-> a string))";
        "(val f : (-> (list a) string))";
        "(type (t a) opaque)\n(val f : (-> (t a) string))" ]
    in
    List.iter (fun n -> refused n) shapes;
    (* with an audit each one parses *)
    List.iter
      (fun n ->
        let n = String.sub n 0 (String.length n - 1) ^ " (audit \"reviewed\"))" in
        match Nl.Nli.parse ~file:"x.nli" n with Ok _ -> () | Error ds -> failwith ("audit not accepted: " ^ n ^ ": " ^ (List.hd ds).message))
      shapes;
    (* transparent file types are looked through; only opaque ones are exempt *)
    refused "(type (id a) a)\n(val f : (-> Req.text (id a)))";
    refused "(type (p a) (-> a string))\n(val mk : (-> unit (p a)))";
    refused "(type (r a) (record (f : (-> a string))))\n(val mk : (-> unit (r a)))";
    refused "(type r (record (f : (-> a string))))\n(val mk : (-> unit r))";
    (* two-step laundering through a non-parameterised opaque *)
    refused "(type box opaque)\n(val put : (-> a box))\n(val take : (-> box string))";
    refused "(type box opaque)\n(val put : (-> (list a) box))\n(val take : (-> box string))";
    (match with_nli "(type box opaque)\n(val put : (-> a box))\n(val take : (-> box string))" with
     | [ d ] -> Run.eq ~show:Fun.id (String.sub d.message 0 6) "`take`"
     | ds -> failwith (String.concat "," (codes ds)));
    clean "(type box opaque)\n(val put : (-> a box))\n(val get : (-> box int))";
    (* (e) covers any result that contains a string-like leaf, except a (catch string) error *)
    List.iter refused
      [ "(val f : (-> a (list string)))"; "(val f : (-> a (option string)))"; "(val f : (-> a (tuple string int)))";
        "(val f : (-> a (result string string)))"; "(val f : (-> (t a) (result a string)))\n(type (t a) opaque)";
        "(type r (record (s : string)))\n(val f : (-> a r))" ];
    (* the arrow exemption is a printer only *)
    refused "(val f : (-> (-> a b) (list a) string))";
    refused "(val f : (-> (-> a unit) a string))";
    refused "(val f : (-> (option (-> a unit)) a string))";
    clean "(val f : (-> (-> Buffer.t unit) a unit))";
    refused "(val f : (-> a (ref string) unit))";
    refused "(val f : (-> a (array string) unit))";
    (match with_nli "(val f : (-> a Yojson.Safe.t))" with
     | [ d ] -> Run.eq ~show:Fun.id d.message "`f` can turn any type into `Yojson.Safe.t`; add `(audit \"...\")` (clause e: type variable `a` in a parameter with a string-like result)"
     | ds -> failwith (String.concat "," (codes ds)));
    (* a type variable carried through an opaque type, a (catch ..) result, type abbreviations and record fields *)
    refused "(type box opaque)\n(val put : (-> (-> unit a) box))\n(val take : (-> box string))";
    refused "(type box opaque)\n(val put : (-> (option (-> unit a)) box))\n(val take : (-> box string))";
    (match with_nli "(type box opaque)\n(val put : (-> (-> unit a) box))\n(val take : (-> box string))" with
     | [ d ] -> Run.eq ~show:Fun.id (String.sub d.message 0 6) "`take`"
     | ds -> failwith (String.concat "," (codes ds)));
    refused "(type (t a) opaque)\n(val pop : (-> (t a) (result (result int string) string)) (catch string))";
    clean "(type (t a) opaque)\n(val pop : (-> (t a) (result a string)) (catch string))";
    clean "(type (pp a) (-> a string))\n(val int : (pp int))";
    clean "(type (t a) (-> Format.formatter a unit))\n(val int : (t int))";
    refused "(type (pp a) (-> a string))\n(val any : (pp a))";
    refused "(type r (record (f : (option (-> a string)))))\n(val mk : (-> unit r))";
    (match with_nli "(val f : (-> a (ref string) unit))" with
     | [ d ] -> Run.eq ~show:Fun.id d.message "`f` can turn any type into a writable parameter; add `(audit \"...\")` (clause e: type variable `a` in a parameter with a writable string-like parameter)"
     | ds -> failwith (String.concat "," (codes ds)));
    (* substituted definitions reach clauses (a)/(c); (d) on definition arrows *)
    List.iter refused
      [ "(type (pp a) (-> a string))\n(val k : (pp Req.text))";
        "(type (pp a) (-> a string))\n(val k : (pp Secret.t))";
        "(type (pp a) (-> a string))\n(val k : (-> unit (pp Req.text)))";
        "(type (pp a) (-> a string))\n(type s (pp Req.text))\n(val k : (-> unit s))";
        "(type q opaque)\n(val mk : (-> Req.text q))\n(type (pp a) (-> a string))\n(val k : (pp q))";
        "(type s (-> string c))\n(val v : (-> unit s))";
        "(type (sw a b) (-> b a))\n(type s (sw c string))\n(val v : (-> unit s))" ];
    clean "(type (pp a) (-> a string))\n(val k : (pp int))";
    clean "(type s (-> string int))\n(val v : (-> unit s))";
    (* a chain of shared definitions is instantiated once each *)
    (let n = 20 in
     let b = Buffer.create 1024 in
     for i = 0 to n - 1 do Buffer.add_string b (Printf.sprintf "(type t%d (tuple t%d t%d))\n" i (i + 1) (i + 1)) done;
     Buffer.add_string b (Printf.sprintf "(type t%d int)\n(val f : (-> unit t0))" n);
     let t0 = Unix.gettimeofday () in
     (match Nl.Nli.parse ~file:"x.nli" (Buffer.contents b) with Ok _ -> () | Error _ -> failwith "chain refused");
     if Unix.gettimeofday () -. t0 > 1.0 then failwith "definition chain is exponential");
    (* a polymorphically recursive definition is expanded one level deep (terminates);
       nest has no arrow (clean), m2's one-level arrow (-> int string) has no type variable (clean) *)
    clean "(type (l a) (| N (C a (l (list a)))))\n(val v : (-> unit (l int)))";
    clean "(type (ta x) (| (A (ta (list x))) (W (-> x string))))\n(val v : (-> unit (ta int)))";
    clean "(type (ta x) (| (A (tb (list x))) Z))\n(type (tb y) (| (B (ta (option y))) (W (-> y string))))\n(val v : (-> unit (ta int)))";
    (* (d) on a definition arrow counts variables bound by the val's own parameters *)
    clean "(type (lazy a) (-> unit a))\n(val from-val : (-> a (lazy a)))";
    clean "(type (lazy a) (-> unit a))\n(val force : (-> (lazy a) a))";
    clean "(type (r a) (record (get : (-> unit a))))\n(val mk : (-> a (r a)))";
    (* a swap of the arguments is fully inspected; only growing arguments stop the expansion *)
    List.iter refused
      [ "(type (l a b) (| N (C (l b a)) (P (-> a string))))\n(val v : (-> unit (l int Req.text)))";
        "(type (l a b) (| N (C (l b a)) (P (-> a string))))\n(val v : (-> unit (l Req.text int)))";
        "(type (ta a) (| N (C (tb a int))))\n(type (tb x y) (| M (D (tb y x)) (P (-> x string))))\n(val v : (-> unit (ta Req.text)))" ];
    clean "(type (l a b) (| N (C (l (list b) a)) (P (-> a int))))\n(val v : (-> unit (l int Req.text)))";
    (* swap+growth; the first grown instance is expanded once more *)
    List.iter refused
      [ "(type (l a b) (| N (C (l b (list a))) (P (-> a string))))\n(val v : (-> unit (l int Req.text)))";
        "(type (l a b) (| N (C (l (list b) a)) (P (-> a string))))\n(val v : (-> unit (l int Req.text)))" ];
    (* depth 2 on growth terminates: a definition growing in both arguments, and two growing ones *)
    clean "(type (l a b) (| N (C (l (list b) (option a))) (P (-> a int))))\n(val v : (-> unit (l int Req.text)))";
    clean "(type (ta x) (| (A (tb (list x))) (W (-> x int))))\n(type (tb y) (| (B (ta (option y))) (V (-> y int))))\n(val v : (-> unit (ta Req.text)))";
    (* (e) counts a variable in a positive position of a parameter arrow (its
       result, its parameter's parameter, ...): the stub can obtain an [a] there *)
    List.iter refused
      [ "(val f : (-> (-> unit a) string))"; "(val f : (-> (-> int a) (list string)))"; "(val f : (-> (option (-> unit a)) string))";
        "(val f : (-> (list (-> unit a)) Buffer.t unit))"; "(val f : (-> (-> (-> a unit) unit) string))";
        "(type (g a) (record (get : (-> unit a))))\n(val h : (-> (option (g a)) string))";
        "(type (y a) (-> unit a))\n(val f : (-> (y b) string))" ];
    (match with_nli "(val f : (-> (-> unit a) string))" with
     | [ d ] -> Run.eq ~show:Fun.id d.message "`f` can turn any type into `string`; add `(audit \"...\")` (clause e: type variable `a` in a parameter with a string-like result)"
     | ds -> failwith (String.concat "," (codes ds)));
    (* a variable only in a negative position (the stub can give an [a], not obtain one) stays honest *)
    clean "(val f : (-> (-> a unit) string))";
    clean "(val f : (-> (-> (-> (-> a unit) unit) unit) string))";
    clean "(val f : (-> (-> a string) (-> unit a) string))";
    (* an arrow the stub supplies to the user's callback is checked by (e) as if returned *)
    List.iter refused
      [ "(val with-pp : (-> (-> (-> a string) b) b))"; "(val f : (-> (-> (-> a string) string) string))";
        "(val f : (-> (-> (-> a Buffer.t unit) b) b))"; "(val f : (-> (-> (-> a string) unit) string))";
        "(val f : (-> unit (option (-> a string))))" ];
    List.iter clean
      [ "(val f : (-> (-> Format.formatter a unit) (list a) string))"; "(val f : (-> (-> Format.formatter a unit) a string))";
        "(val f : (-> (-> a string) string))"; "(val f : (-> (-> a unit) string))";
        "(val f : (-> (-> (-> int string) b) b))" ];
    (* the printer is the stub's, so it launders even when the stub also supplies the [a] *)
    refused "(val f : (-> (-> (-> a string) a b) b))";
    clean "(type (t a) opaque)\n(val f : (-> unit (t a)))";
    clean "(val f : (-> (-> a b) (list a) (list b)))";
    clean "(val f : (-> (-> a string) (list a) string))";
    clean "(type (t a) opaque)\n(val take! : (-> (t a) (result a string)) (catch string))";
    (* a typed catch row's error position is exempt as (catch string)'s is; the Ok side is not *)
    clean "(type (t a) opaque)\n(val take! : (-> (t a) (result a (| (Failure string) Not_found))) (catch Failure Not_found))";
    clean "(type (t a) opaque)\n(val take! : (-> (t a) (result a (| (Unix_error string string string)))) (catch Unix_error))";
    refused "(type (t a) opaque)\n(val take! : (-> (t a) (result string (| (Failure string)))) (catch Failure))";
    refused "(type (t a) opaque)\n(val take! : (-> (t a) (result (result int string) (| Not_found))) (catch Not_found))";
    clean "(val f : (-> (-> unit a) a))";
    clean "(type t opaque)\n(val f : (-> unit t))";
    (match with_nli "(val launder : (-> a b))" with
     | [ d ] -> Run.eq ~show:Fun.id d.message "`launder` can produce any type from nothing; add `(audit \"...\")` (clause d: a result type variable `b` occurs in no parameter)"
     | ds -> failwith (String.concat "," (codes ds)));
    match with_nli "(val f : (-> a string))" with
    | [ d ] -> Run.eq ~show:Fun.id d.message "`f` can turn any type into `string`; add `(audit \"...\")` (clause e: type variable `a` in a parameter with a string-like result)"
    | ds -> failwith (String.concat "," (codes ds)));
  Run.register "nli: every repo .nli passes the audit rule" (fun () ->
    let rec root d = if Sys.file_exists (Filename.concat d "dune-project") then d else root (Filename.dirname d) in
    let rec walk d =
      Array.to_list (Sys.readdir d)
      |> List.concat_map (fun n ->
             let p = Filename.concat d n in
             if n = "_build" || n = ".git" || n = "_opam" then []
             else if (try Sys.is_directory p with _ -> false) then walk p
             else if Filename.check_suffix n ".nli" then [ p ]
             else [])
    in
    let files = walk (Filename.dirname (root (Sys.getcwd ()))) in
    if files = [] then failwith "no .nli found";
    List.iter
      (fun f ->
        let src = In_channel.with_open_bin f In_channel.input_all in
        match Nl.Nli.parse ~prelude:(Filename.basename (Filename.dirname f) = "prelude") ~file:f src with
        | Ok _ -> ()
        | Error ds ->
            if List.exists (fun (d : Nl.Diag.t) -> d.code = "nli/provenance-audit") ds then failwith ("provenance-audit in " ^ f ^ ": " ^ (List.hd ds).message))
      files);
  Run.register "nli: provenance message" (fun () ->
    match with_nli "(val f : (-> Req.text string))" with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message "`f` turns `Req.text` into `string`; add `(audit \"...\")` or keep the result `Req.text`";
        Run.eq ~show:Fun.id (Option.value ~default:"" d.expected) "(audit \"reason\")"
    | ds -> failwith (String.concat "," (codes ds)));
  Run.register "nli: Obj forbidden" (fun () ->
    match Nl.Nli.parse ~file:"x.nli" "(val magic : (-> a b) (shim \"Obj.magic\") (audit \"x\"))" with
    | Ok [ item ] ->
        let attrs = match item with Nl.Nli.NVal { attrs; _ } | NType { attrs; _ } -> attrs in
        let p = List.find_map (function Nl.Nli.Shim p -> Some p | _ -> None) attrs in
        Run.eq (Option.map Nl.Nli.forbidden_ocaml_path p) (Some true);
        Run.eq (Nl.Nli.forbidden_ocaml_path "Stdlib.Obj.repr") true;
        (* Obj's refusal does not point at Par *)
        let d = Nl.Nli.forbidden_import ~span:Nl.Loc.dummy ~path:[] "Obj.magic" in
        Run.eq ~show:Fun.id d.message "Obj.magic is not importable; `Obj` defeats the type system and the provenance types; declare the real type (11 §6)";
        Run.eq (List.exists (fun (f : Nl.Diag.fix) -> List.mem "Par" (String.split_on_char (Char.chr 32) f.title)) d.fixes) false
    | _ -> failwith "parse");
  Run.register "nli: provenance opaque message" (fun () ->
    match with_nli "(type t opaque)\n(val mk : (-> Req.text t))\n(val get : (-> t string))" with
    | [ d ] -> Run.eq ~show:Fun.id d.message "`get` turns `Req.text` into `string` through the file's opaque `t`; add `(audit \"...\")` or keep the result `Req.text`"
    | ds -> failwith (String.concat "," (codes ds)));
  Run.register "trust: provenance counts" (fun () ->
    let a = Nl.Driver.analyse ~file:(setup ()) program in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 5);
  Run.register "audit: --provenance lines" (fun () ->
    let file = setup () in
    let _, out = Nl.Out.capture (fun () -> Nl.Tools.audit_provenance (Nl.Driver.default_opts ()) [ file ]) in
    let lines = List.filter (( <> ) "") (String.split_on_char '\n' out) in
    let get l k = Yojson.Safe.Util.(member k (Yojson.Safe.from_string l)) in
    Run.eq ~show:(String.concat ",") (List.map (fun l -> Yojson.Safe.Util.to_string (get l "kind")) lines) [ "unchecked"; "unchecked"; "raw"; "reveal"; "nli" ];
    Run.eq ~show:(String.concat ",") (List.map (fun l -> Yojson.Safe.Util.to_string (get l "item")) lines) [ "Req.unchecked"; "Req.unchecked"; "Html.raw"; "Secret.reveal"; "X.f" ];
    let last = List.nth lines 4 in
    Run.eq ~show:Fun.id (Yojson.Safe.Util.to_string (get last "reason")) "trusted";
    Run.eq (Yojson.Safe.Util.to_int (get (List.hd lines) "line")) 2;
    Run.eq (Yojson.Safe.Util.to_string (get (List.hd lines) "file")) file);
  (* a laundering item also marked sendable counts in trust.provenance *)
  Run.register "trust: provenance counts sendable launders" (fun () ->
    let prog = "(import X (ocaml \"x.nli\"))\n(fn a ((t : Req.text)) : string (X.f t))\n" in
    let d = tmp [ ("x.nli", "(val f : (-> Req.text string) (shim \"Fun.id\") sendable (audit \"x\"))\n"); ("t.nl", prog) ] in
    let file = Filename.concat d "t.nl" in
    let a = Nl.Driver.analyse ~file prog in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 1;
    let _, out = Nl.Out.capture (fun () -> Nl.Tools.audit_provenance (Nl.Driver.default_opts ()) [ file ]) in
    let lines = List.filter (( <> ) "") (String.split_on_char '\n' out) in
    Run.eq (List.length lines) 1);
  (* two audited items on one shim are two sites, named by their nl path *)
  Run.register "trust: provenance names items by nl path" (fun () ->
    let prog = "(import X (ocaml \"x.nli\"))\n(fn a ((t : Req.text)) : string (^ (X.f t) (X.g t)))\n" in
    let d =
      tmp
        [ ("x.nli", "(val f : (-> Req.text string) (shim \"Fun.id\") (audit \"x\"))\n(val g : (-> Req.text string) (shim \"Fun.id\") (audit \"y\"))\n"); ("t.nl", prog) ]
    in
    let file = Filename.concat d "t.nl" in
    let a = Nl.Driver.analyse ~file prog in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 2;
    let _, out = Nl.Out.capture (fun () -> Nl.Tools.audit_provenance (Nl.Driver.default_opts ()) [ file ]) in
    let lines = List.filter (( <> ) "") (String.split_on_char '\n' out) in
    let item l = Yojson.Safe.Util.(to_string (member "item" (Yojson.Safe.from_string l))) in
    Run.eq ~show:(String.concat ",") (List.map item lines) [ "X.f"; "X.g" ]);
  (* Https.origin-of-config? is a counted escape, each call site once; Https.origin is not *)
  Run.register "trust: provenance counts Https.origin-of-config?" (fun () ->
    let prog =
      "(fn cfg ((s : string)) : (option Https.origin) (Https.origin-of-config? s))\n\
       (fn cfg2 ((s : string)) : bool (Option.is_some (Https.origin-of-config? s)))\n\
       (val lit : Https.origin (Https.origin \"https://a.example.com\"))\n"
    in
    let d = tmp [ ("t.nl", prog) ] in
    let file = Filename.concat d "t.nl" in
    let a = Nl.Driver.analyse ~file prog in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 2;
    let _, out = Nl.Out.capture (fun () -> Nl.Tools.audit_provenance (Nl.Driver.default_opts ()) [ file ]) in
    let lines = List.filter (( <> ) "") (String.split_on_char '\n' out) in
    let get k l = Yojson.Safe.Util.(to_string (member k (Yojson.Safe.from_string l))) in
    Run.eq ~show:(String.concat ",") (List.map (get "kind") lines) [ "origin_of_config"; "origin_of_config" ];
    Run.eq ~show:(String.concat ",") (List.map (get "item") lines) [ "Https.origin-of-config?"; "Https.origin-of-config?" ])

(* Https.get-url? is a counted escape beside origin-of-config?, each call site once *)
let () =
  Run.register "trust: provenance counts Https.get-url?" (fun () ->
    let prog =
      "(fn tile ((s : string)) : (option Https.request) (Https.get-url? s))\n\
       (fn font ((s : string)) : bool (Option.is_some (Https.get-url? s)))\n"
    in
    let d = tmp [ ("t.nl", prog) ] in
    let file = Filename.concat d "t.nl" in
    let a = Nl.Driver.analyse ~file prog in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 2;
    let _, out = Nl.Out.capture (fun () -> Nl.Tools.audit_provenance (Nl.Driver.default_opts ()) [ file ]) in
    let lines = List.filter (( <> ) "") (String.split_on_char '\n' out) in
    let get k l = Yojson.Safe.Util.(to_string (member k (Yojson.Safe.from_string l))) in
    Run.eq ~show:(String.concat ",") (List.map (get "kind") lines) [ "get_url"; "get_url" ];
    Run.eq ~show:(String.concat ",") (List.map (get "item") lines) [ "Https.get-url?"; "Https.get-url?" ])

(* the audit message names the type actually found *)
let () =
  Run.register "nli: provenance message names Req.json and its view" (fun () ->
    let msg src = match with_nli src with [ d ] -> d.message | ds -> failwith (String.concat "," (codes ds)) in
    Run.eq ~show:Fun.id (msg "(val f : (-> Req.json string))") "`f` turns `Req.json` into `string`; add `(audit \"...\")` or keep the result `Req.json`";
    Run.eq ~show:Fun.id (msg "(val f : (-> Req.json-view string))") "`f` turns `Req.json-view` into `string`; add `(audit \"...\")` or keep the result `Req.json-view`";
    Run.eq ~show:Fun.id (msg "(val f : (-> Secret.t string))") "`f` turns `Secret.t` into `string`; add `(audit \"...\")` or keep the result `Secret.t`")

(* a user .nli val that builds a Sql.query from a string-like parameter would bypass sql/non-literal
   (its sibling .ml is copied into the project): it needs (audit "..") and counts in trust.provenance *)
let () =
  Run.register "nli: provenance Sql.query from a string" (fun () ->
    refused "(val q : (-> string (Sql.query unit unit Sql.read)))";
    refused "(val q : (-> Req.text (Sql.query unit unit Sql.read)))";
    refused "(val q : (-> a (Sql.query unit unit Sql.read)))";
    refused "(val q : (-> int string (option (Sql.query unit unit Sql.read))))";
    refused "(val q : (-> string (result (list (Sql.query unit unit (Sql.write Sql.any-conflict))) string)))";
    refused "(type w (record (q : (Sql.query unit unit Sql.read))))\n(val q : (-> string w))";
    clean "(val q : (Sql.query unit unit Sql.read))";
    clean "(val q : (-> int (Sql.query unit unit Sql.read)))";
    clean "(val q : (-> string (Sql.query unit unit Sql.read)) (audit \"reviewed: the text is a constant\"))";
    (* a generated module (non-arrow vals) is unaffected *)
    clean (Run.read "nl/tests/unit/sql/gen/blogPosts.nli");
    clean (Run.read "nl/tests/unit/sql/gen/insertOrder.nli"));
  Run.register "nli: provenance raw query fixture" (fun () ->
    let prog =
      "(import Raw (ocaml \"raw.nli\"))\n\
       (fn run ((c : (Sql.conn Sql.ro)) (s : string)) : (result (list unit) Sql.error) (Sql.fetch c (Raw.q s) ()))\n"
    in
    let raw_ml = "let q s = Nl_rt.Sql.read_query s Nl_rt.Sql.no_params Nl_rt.Sql.no_rows\n" in
    let run nli =
      let d = tmp [ ("raw.nli", nli); ("raw.ml", raw_ml); ("t.nl", prog) ] in
      Nl.Driver.analyse ~file:(Filename.concat d "t.nl") prog
    in
    let a = run "(val q : (-> string (Sql.query unit unit Sql.read)))\n" in
    (* the refused import leaves Raw.q unbound too *)
    Run.eq ~show:(String.concat ",") (List.sort compare (codes a.diags)) [ "nli/provenance-audit"; "type/unbound" ];
    Run.contains (List.find (fun (d : Nl.Diag.t) -> d.code = "nli/provenance-audit") a.diags).message "builds a `Sql.query` from `string`";
    let a = run "(val q : (-> string (Sql.query unit unit Sql.read)) (audit \"reviewed\"))\n" in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 1)

(* A user .nli val that builds an Https.origin or Https.request from a string-like
   parameter, request text, an obtainable type variable or a file opaque type would bypass https/non-literal-origin
   (its sibling .ml can call Nl_rt_https.origin_opt on its own text): it needs (audit ".."), as Regex.t does *)
let () =
  Run.register "nli: provenance Https.origin and Https.request from a text" (fun () ->
    let msg src = match with_nli src with [ d ] -> (d.code, d.message) | ds -> failwith (String.concat "," (codes ds)) in
    Run.eq ~show:(fun (c, m) -> c ^ ": " ^ m) (msg "(val mk : (-> string Https.origin))\n")
      ("nli/provenance-audit", "`mk` builds a `Https.origin` from `string`, a text the compiler never read (https/non-literal-origin); add `(audit \"...\")`");
    Run.eq ~show:(fun (c, m) -> c ^ ": " ^ m) (msg "(val rq : (-> Https.origin string Https.request))\n")
      ("nli/provenance-audit", "`rq` builds a `Https.request` from `string`, a text the compiler never read (https/non-literal-origin); add `(audit \"...\")`");
    refused "(val mk : (-> Req.text Https.origin))";
    refused "(val mk : (-> a Https.origin))";
    refused "(val mk : (-> string (option Https.origin)))";
    refused "(val mk : (-> (list string) (result Https.origin string)))";
    refused "(type h opaque)\n(val mk : (-> h Https.origin))";
    refused "(type w (record (o : Https.origin)))\n(val mk : (-> string w))";
    clean "(val mk : (-> string Https.origin) (audit \"reviewed: the text is a constant\"))";
    clean "(val relabel : (-> Https.origin Https.origin))";
    clean "(val again : (-> Https.request Https.request))";
    clean "(val pick : (-> Https.origin Https.request))";
    clean "(val mk : (-> int Https.origin))";
    clean "(val o : Https.origin)";
    clean "(val st : (-> Https.response int))";
    (* an Eio capability parameter can read configuration, so it is a text source for an Https
       result; a zero-text parameter still is not *)
    Run.eq ~show:(fun (c, m) -> c ^ ": " ^ m) (msg "(val up : (-> Eio.env Https.origin))\n")
      ("nli/provenance-audit", "`up` builds a `Https.origin` from `Eio.env`, a text the compiler never read (https/non-literal-origin); add `(audit \"...\")`");
    refused "(val rq : (-> Eio.path Https.request))";
    refused "(val up : (-> Eio.Disk.t Https.origin))";
    refused "(val up : (-> (list Eio.buf-read) (option Https.origin)))";
    refused "(type cfg (record (e : Eio.env)))\n(val up : (-> cfg Https.origin))";
    clean "(val up : (-> Eio.env Https.origin) (audit \"reviewed: reads one fixed key\"))";
    clean "(val mk : (-> int Https.origin))";
    clean "(val n : (-> Eio.env int))")

(* a user .nli val whose RESULT holds an Https.client needs (audit ..) whatever its parameters: a
   sibling .ml could build it with its own dialler and anchors (the OCaml-only seams), past client-of-env *)
let () =
  Run.register "nli: provenance Https.client in a result" (fun () ->
    let msg src = match with_nli src with [ d ] -> (d.code, d.message) | ds -> failwith (String.concat "," (codes ds)) in
    Run.eq ~show:(fun (c, m) -> c ^ ": " ^ m) (msg "(val up : (-> Eio.env Https.client))\n")
      ("nli/provenance-audit", "`up` returns an `Https.client` or `Https.trust` built outside the prelude Https; add `(audit \"...\")`");
    refused "(val t : (-> unit Https.trust))";
    refused "(val t : Https.trust)";
    clean "(val t : (-> Eio.env Https.trust) (audit \"reviewed: the system store\"))";
    clean "(val use : (-> Https.trust int))";
    refused "(val c : Https.client)";
    refused "(val c : (-> unit (option Https.client)))";
    refused "(val c : (-> int (result Https.client string)))";
    refused "(type w (record (c : Https.client)))\n(val c : (-> unit w))";
    clean "(val c : (-> Eio.env Https.client) (audit \"reviewed: the real client\"))";
    clean "(val use : (-> Https.client int))";
    (* the audited val is counted in trust.provenance *)
    let d = tmp [ ("x.nli", "(val c : (-> Eio.env Https.client) (audit \"reviewed\"))\n"); ("x.ml", "let c _env = failwith \"unused\"\n") ] in
    let prog = "(import X (ocaml \"x.nli\"))\n(fn mk ((e : Eio.env)) : Https.client (X.c e))\n" in
    let a = Nl.Driver.analyse ~file:(Filename.concat d "t.nl") prog in
    Run.eq ~show:(String.concat ",") (codes a.diags) [];
    Run.eq a.trust.provenance 1)

(* Clause (a) by polarity. From the stub's side a val's parameters are received (negative), its result
   given (positive), each arrow parameter flips; a T received and an S given launder. Every argument of a
   non-covariant head and every mutable field is both (invariant). *)
let fetch_types =
  "(type items-in (record (key : Req.text) (limit : int)))\n\
   (type item-row (record (title : (option string))))\n\
   (type loaders (record (items : (-> items-in (list item-row)))))\n"

let init_polarity () =
  Run.register "nli: provenance polarity: a val that consumes a record of user functions is honest" (fun () ->
      clean (fetch_types ^ "(val get-counts : (-> loaders int))"));
  Run.register "nli: provenance polarity: a user fetcher as a parameter is honest" (fun () ->
      clean (fetch_types ^ "(val g3 : (-> (-> items-in (list item-row)) int))"));
  Run.register "nli: provenance polarity: an S only received is honest" (fun () ->
      clean "(val g4 : (-> (-> int string) Req.text int))");
  Run.register "nli: provenance polarity: a T only given (the stub mints it) is honest" (fun () ->
      clean "(val f : (-> (-> Req.text unit) string))");
  Run.register "nli: provenance polarity: a stub that supplies the fetcher is refused" (fun () ->
      refused (fetch_types ^ "(val mk-loaders : (-> unit loaders))"));
  Run.register "nli: provenance polarity: (ref loaders) is invariant, refused" (fun () ->
      refused (fetch_types ^ "(val f : (-> (ref loaders) unit))"));
  Run.register "nli: provenance polarity: an other module's type over loaders is invariant, refused" (fun () ->
      refused (fetch_types ^ "(val f : (-> (Other.box loaders) unit))"));
  Run.register "nli: provenance polarity: a mutable field holding a fetcher is refused" (fun () ->
      refused (fetch_types ^ "(type mbox (record (mutable m : loaders)))\n(val f : (-> mbox unit))"));
  Run.register "nli: provenance polarity: a double flip gives the stub's arrow to the user, refused" (fun () ->
      refused (fetch_types ^ "(val f : (-> (-> (-> items-in (list item-row)) unit) int))"));
  Run.register "nli: provenance polarity: per-occurrence polarity through a body using its parameter both ways" (fun () ->
      refused "(type (cell a) (record (get : (-> unit a)) (set : (-> a unit))))\n(val f : (-> unit (cell (-> Req.text string))))");
  Run.register "nli: provenance polarity: (cell items-in) received, verdict by the walk" (fun () ->
      clean (fetch_types ^ "(type (cell a) (record (get : (-> unit a)) (set : (-> a unit))))\n(val f : (-> (cell items-in) int))"));
  Run.register "nli: provenance polarity: a callback handed a loaders the stub built is refused" (fun () ->
      refused (fetch_types ^ "(val f : (-> (-> loaders unit) unit))"));
  Run.register "nli: provenance polarity: a nested mutable fetcher field is refused" (fun () ->
      refused (fetch_types ^ "(type box (record (mutable m : loaders)))\n(val f : (-> (option (list box)) unit))"));
  Run.register "nli: provenance polarity: an arrow under ref is invariant, refused" (fun () ->
      refused (fetch_types ^ "(val f : (-> (ref (-> items-in (list item-row))) unit))"));
  Run.register "nli: provenance polarity: Buffer.t is S at Both, refused" (fun () ->
      refused "(val f : (-> Req.text Buffer.t unit))")

(* dotted same-file types, prelude types that reach a tainted type,
   unused and mis-applied type parameters, and further polarity cases *)
let init_polarity_more () =
  Run.register "nli: provenance: a dotted same-file opaque is tainted" (fun () ->
      refused "(type Sub.t opaque)\n(val mk : (-> Req.text Sub.t))\n(val get : (-> Sub.t string))");
  Run.register "nli: provenance: a dotted same-file record is entered" (fun () ->
      refused "(type Sub.f (record (posts : (-> Req.text string))))\n(val mk : (-> unit Sub.f))");
  Run.register "nli: provenance: Web.method received, string given, is refused" (fun () ->
      refused "(val f : (-> Web.method string))");
  Run.register "nli: provenance: Route.failure received, string given, is refused" (fun () ->
      refused "(val f : (-> Route.failure string))");
  Run.register "nli: provenance: a tainted prelude type only received, no text back, is honest" (fun () ->
      clean "(val f : (-> Web.method int))";
      clean "(val g : (-> Route.failure bool))");
  Run.register "nli: provenance: a tainted prelude type only given follows the polarity rule (honest)" (fun () ->
      clean "(val f : (-> unit Web.method))");
  Run.register "nli: provenance: an argument to an unused type parameter is walked" (fun () ->
      refused "(type (ph a) (record (n : int)))\n(val f : (-> unit (ph (-> Req.text string))))");
  Run.register "nli: provenance: an arity mismatch walks every argument as Both" (fun () ->
      refused "(type (one a) (record (v : a)))\n(val f : (-> (one Req.text string) unit))");
  Run.register "nli: provenance: Secret.t from a callback, string given, is refused" (fun () ->
      refused "(val f : (-> (-> unit Secret.t) string))");
  Run.register "nli: provenance: mutual recursion flips polarity each cycle" (fun () ->
      let tys = "(type p (record (k : (-> q unit)) (out : string)))\n(type q (record (k2 : (-> p unit)) (t : Req.text)))\n" in
      refused (tys ^ "(val f : (-> q unit))");
      clean (tys ^ "(val g : (-> p unit))"));
  Run.register "nli: provenance: a tainted opaque under a callback, by polarity" (fun () ->
      let o = "(type t opaque)\n(val mk : (-> Req.text t))\n" in
      refused (o ^ "(val f : (-> (-> unit t) string))");
      clean (o ^ "(val g : (-> (-> t unit) string))"))

let init_polarity_opaques () =
  Run.register "nli: provenance: a dotted opaque and its undotted twin agree in clause (d)" (fun () ->
      clean "(type Sub.t opaque)\n(val mk : (-> unit (Sub.t a)))";
      clean "(type t opaque)\n(val mk : (-> unit (t a)))");
  Run.register "nli: provenance: Web.request (hand-listed opaque) by polarity" (fun () ->
      refused "(val f : (-> Web.request string))";
      clean "(val f : (-> Web.request int))";
      clean "(val f : (-> unit Web.request))");
  Run.register "nli: provenance: Https.request (hand-listed opaque) by polarity" (fun () ->
      refused "(val f : (-> Https.request string))";
      clean "(val f : (-> Https.request int))";
      clean "(val f : (-> unit Https.request))");
  Run.register "nli: provenance: the other hand-listed opaques are tainted" (fun () ->
      refused "(val f : (-> Sql.value string))";
      refused "(val f : (-> Sql.config string))";
      refused "(val f : (-> Mssql.config string))")

let init_polarity_named () =
  Run.register "nli: provenance: the refusal names the tainted type the val reaches" (fun () ->
      match List.filter Nl.Diag.is_error (with_nli "(val f : (-> Sql.value string))") with
      | [ d ] -> Run.contains d.message "`f` turns `Sql.value` into `string`"
      | ds -> failwith (String.concat "," (codes ds)))

(* a prelude type built on a sibling of its own module *)
let init_polarity_prelude () =
  Run.register "nli: provenance prelude: Sql.params (on its sibling Sql.value) by polarity" (fun () ->
      refused "(val f : (-> (Sql.params int) string))";
      (* (-> unit (Sql.params p)) is clause (d) (a result variable in no parameter), so the honest twin is concrete *)
      clean "(val g : (-> unit (Sql.params int)))");
  Run.register "nli: provenance prelude: Web.handler (on its sibling Web.request) by polarity" (fun () ->
      (* (-> request response) is itself tainted: received, with a string given, it is refused; given back
         only, the polarity rule makes it honest *)
      refused "(val f : (-> Web.handler string))";
      clean "(val g : (-> unit Web.handler))");
  Run.register "nli: provenance prelude: the computed prelude taint set, exactly" (fun () ->
      let req, sec = Lazy.force !Nl.Nli.prelude_tainted in
      let show l = String.concat "," (List.sort compare l) in
      Run.eq ~show:Fun.id (show req) (show [ "Route.failure"; "Sql.params"; "Sql.value"; "Web.handler"; "Web.method"; "Web.request" ]);
      Run.eq ~show:Fun.id (show sec) (show [ "Https.request"; "Mssql.config"; "Sql.config" ]))
