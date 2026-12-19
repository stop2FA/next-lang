let init () = ()
let read s = Nl.Reader.read_string ~file:"t" s
let codes r = List.map Nl.Diag.code r.Nl.Reader.diags
let () = Run.register "reader: paths" (fun () ->
  let r = read "(a b)\n(c (d e))" in
  Run.eq (codes r) [];
  match (List.nth r.tops 1).form.node with
  | List (Paren, [_; d]) -> (match d.node with List (_, [_; e]) -> Run.eq e.path [1;1;1] | _ -> failwith "shape")
  | _ -> failwith "shape")
let () = Run.register "reader: brackets preserved, unit" (fun () ->
  let r = read "[1 2] {x 1} ()" in
  Run.eq (List.map (fun t -> match t.Nl.Sexp.form.node with List (b, _) -> b | _ -> failwith "atom") r.tops)
    Nl.Sexp.[Square; Brace; Paren];
  Run.eq (Nl.Sexp.is_unit (List.nth r.tops 2).form) true)
let () = Run.register "reader: a doc line is parse/comment, the form still reads" (fun () ->
  let r = read ";;; Adds.\n;;; Two lines.\n(fn add)" in
  Run.eq (codes r) ["parse/comment"; "parse/comment"];
  Run.eq (List.map (fun t -> Nl.Sexp.to_string t.Nl.Sexp.form) r.tops) ["(fn add)"])
let () = Run.register "reader: one parse/comment per comment, each at its ;" (fun () ->
  let r = read "(a) ; one ; still one\n; two\n(b)" in
  Run.eq (codes r) ["parse/comment"; "parse/comment"];
  Run.eq (List.map (fun (d : Nl.Diag.t) -> d.primary.span.start.off) r.diags) [ 4; 22 ];
  Run.eq (List.length r.tops) 2)
let () = Run.register "reader: unbalanced with recovery" (fun () ->
  let r = read "(a (b)\n(c)\n(d)" in
  Run.eq (codes r) ["parse/unbalanced-paren"];
  Run.eq (List.length r.tops) 3;
  Run.eq (List.map (fun t -> t.Nl.Sexp.broken) r.tops) [true; false; false];
  Run.eq (List.nth r.tops 2).form.path [2])
let () = Run.register "reader: wrong closer kind" (fun () ->
  Run.eq (codes (read "(a]")) ["parse/unbalanced-paren"])
let () = Run.register "reader: bad literal continues" (fun () ->
  let r = read "(a \"\\q\" b)" in
  Run.eq (codes r) ["parse/bad-literal"])
let () = Run.register "reader: top-level atom" (fun () ->
  Run.eq (codes (read "x (a)")) ["parse/unexpected-atom"])
let () = Run.register "reader: utf8 string roundtrip" (fun () ->
  let r = read "(s \"héllo\")" in
  Run.eq (Nl.Sexp.to_string (List.hd r.tops).form) "(s \"héllo\")")
let () = Run.register "reader: unclosed diag at col-1 opener, fix inserts closer" (fun () ->
  let r = read "(a (b)\n(c)\n(d)" in
  let d = List.hd r.diags in
  Run.eq d.primary.path [0];
  Run.eq d.primary.span.start.line 1;
  match d.fixes with
  | [ { applicability = Nl.Diag.Machine; edits = [ Nl.Diag.Insert_after { path = [0; 1]; insert_after = ")"; _ } ]; _ } ] -> ()
  | _ -> failwith "fix shape")
let () = Run.register "reader: eof unclosed reports at eof" (fun () ->
  let r = read "(a)\n(b (c" in
  Run.eq (codes r) ["parse/unbalanced-paren"; "parse/unbalanced-paren"];
  Run.eq (List.length r.tops) 2;
  Run.eq (List.map (fun (d : Nl.Diag.t) -> d.primary.span.start.off) r.diags) [7; 4];
  Run.eq (List.map (fun (d : Nl.Diag.t) -> d.primary.path) r.diags) [[1;1]; [1]])
let () = Run.register "reader: wrong closer recovers at next col-1 paren" (fun () ->
  let r = read "(a]\n(b)" in
  Run.eq (codes r) ["parse/unbalanced-paren"];
  Run.eq (List.map (fun t -> Nl.Sexp.to_string t.Nl.Sexp.form) r.tops) ["(b)"];
  Run.eq (List.hd r.diags).primary.span.start.off 2)
let () = Run.register "reader: extra closer" (fun () ->
  let r = read "(a))\n(b)" in
  Run.eq (codes r) ["parse/unbalanced-paren"];
  Run.eq (List.length r.tops) 2)
let () = Run.register "reader: bad literal keeps form, atom fix" (fun () ->
  let r = read "(a 1_ b)" in
  Run.eq (List.map (fun t -> Nl.Sexp.to_string t.Nl.Sexp.form) r.tops) ["(a b)"];
  let r = read "x" in
  match (List.hd r.diags).fixes with
  | [ { applicability = Nl.Diag.Maybe; edits = [ Nl.Diag.Replace { path = [0]; replace = "(x)"; _ } ]; _ } ] -> ()
  | _ -> failwith "fix shape")
let () = Run.register "reader: trailing doc line is parse/comment" (fun () ->
  let r = read "(a)\n;;; tail" in
  Run.eq (codes r) ["parse/comment"];
  Run.eq (List.length r.tops) 1)
let () = Run.register "reader: bad literal path and re-indexing" (fun () ->
  let r = read "(a 1_ b)" in
  Run.eq (List.hd r.diags).primary.path [0];
  match (List.hd r.tops).form.node with
  | List (_, [_; b]) -> Run.eq b.path [0;1]
  | _ -> failwith "shape")
let () = Run.register "reader: comment before a resync form, form and other diags kept" (fun () ->
  let r = read "(a\n;;; doc\n(b)" in
  Run.eq (codes r) ["parse/comment"; "parse/unbalanced-paren"];
  Run.eq (List.length r.tops) 2)
let () = Run.register "reader: a broken char literal before ;; is parse/bad-literal, then parse/comment at the second ;" (fun () ->
  let r = read "(f ';; x)\n(g)" in
  Run.eq (List.sort compare (codes r)) ["parse/bad-literal"; "parse/comment"; "parse/unbalanced-paren"];
  Run.eq (List.find_map (fun (d : Nl.Diag.t) -> if d.code = "parse/comment" then Some d.primary.span.start.off else None) r.diags) (Some 5))
let () = Run.register "reader: a comment in a string is text" (fun () ->
  let r = read "(s \"; not a comment\" ';')" in
  Run.eq (codes r) [])
let () = Run.register "emit: a file with ;;; doc comments is refused, nothing is emitted" (fun () ->
  let a = Nl.Driver.analyse ~file:"t.nl" ";;; file\n\n;;; Adds one.\n(fn f ((x : int)) : int (+ x 1))\n" in
  Run.eq (List.map Nl.Diag.code (List.filter Nl.Diag.is_error a.diags)) ["parse/comment"; "parse/comment"];
  Run.eq (a.tast = None) true)
let () = Run.register "emit: no doc comment in the emitted .ml with examples and a ; in a test name" (fun () ->
  let a = Nl.Driver.analyse ~file:"t.nl" "(sig Api (val f : (-> int int)))\n(fn f ((x : int)) : int (+ x 1))\n(example (= (f 1) 2))\n(test \"f; one\" (= (f 0) 1))\n" in
  match a.tast with
  | Some f ->
      (match Nl.Emit_file.file f with
       | Ok o ->
           let has s sub =
             let n = String.length sub in
             let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
             go 0
           in
           Run.eq (has o.ml "(**") false;
           (match o.mli with Some m -> Run.eq (has m "(**") false | None -> failwith "no .mli emitted")
       | Error _ -> failwith "emit")
  | None -> failwith "check")
