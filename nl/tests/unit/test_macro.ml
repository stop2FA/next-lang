let top s = List.hd (Nl.Reader.read_string ~file:"t" s).tops
let parse ?(globals=[]) s = Nl.Macro.parse ~known_globals:globals (top s)
let codes = function Ok _ -> [] | Error ds -> List.map Nl.Diag.code ds
let init () =
  Run.register "macro: when parses" (fun () ->
    match parse "(defmacro when :usage \"(when t b)\" ((_ test body rest ...) (if test (do body rest ...) ())))" with
    | Ok m -> Run.eq m.name "when"; Run.eq (List.length m.clauses) 1
    | Error _ -> failwith "parse");
  Run.register "macro: missing usage; :doc is an unknown option" (fun () ->
    Run.eq (codes (parse "(defmacro m ((_ x) x))")) ["expand/missing-usage"];
    Run.eq (codes (parse "(defmacro m :usage \"(m x)\" ((_ x) x))")) [];
    (match parse "(defmacro m :doc \"d\" :usage \"(m x)\" ((_ x) x))" with
     | Error [ d ] -> Run.eq d.code "expand/bad-shape"; Run.eq d.message "unknown option :doc (:usage is the macro's example)"
     | _ -> failwith "one diag");
    Run.eq (codes (parse "(defmacro m :doc \"d\" ((_ x) x))")) ["expand/bad-shape"; "expand/missing-usage"];
    ignore (Nl.Codes.lookup "expand/missing-usage"));
  Run.register "macro: ellipsis depth" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"(m 1)\" ((_ x ...) x))")) ["expand/ellipsis-depth"]);
  Run.register "macro: generating macro" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"(m)\" ((_) (defmacro n :usage \"(n)\" ((_) 1))))"))
      ["expand/macro-generating-macro"]);
  Run.register "macro: unbound template id" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"(m 1)\" ((_ x) (helper x)))")) ["expand/unbound-template-id"];
    Run.eq (codes (parse ~globals:["helper"] "(defmacro m :usage \"(m 1)\" ((_ x) (helper x)))")) []);
  Run.register "macro: template binder is not unbound" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"(m 1)\" ((_ a) (let ((tmp a)) tmp)))")) []);
  Run.register "macro: fragments and literals" (fun () ->
    match parse "(defmacro m :usage \"(m x on y)\" :literals (on) ((_ a:ident on b:expr) b))" with
    | Ok m -> Run.eq m.literals ["on"];
              (match m.clauses with [{ pat = PList (Paren, [Single PWild; Single (PVar ("a", Some Ident)); Single (PLit "on"); Single (PVar ("b", Some Expr))]); _ }] -> () | _ -> failwith "pat")
    | Error _ -> failwith "parse");
  Run.register "macro: bad shapes" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"u\" ((x) 1))")) ["expand/bad-shape"];
    Run.eq (codes (parse "(defmacro m :usage \"u\" ((_ a:nope) a))")) ["expand/bad-shape"];
    Run.eq (codes (parse "(defmacro m :usage \"u\" ((_ a ... b ...) a))")) ["expand/bad-shape"]);
  let hdr = "(defmacro m :usage \"u\" " in
  let c body = codes (parse ~globals:[] (hdr ^ body ^ ")")) in
  Run.register "macro: nested depth" (fun () ->
    Run.eq (c "((_ (a b ...) ...) (f a b))" |> List.sort_uniq compare) ["expand/ellipsis-depth"; "expand/unbound-template-id"];
    Run.eq (codes (parse ~globals:["f"] (hdr ^ "((_ (a b ...) ...) (f a b))")) |> List.sort_uniq compare) ["expand/ellipsis-depth"];
    Run.eq (codes (parse ~globals:["f"] (hdr ^ "((_ (a b ...) ...) (f (a b ...) ...))"))) [];
    Run.eq (codes (parse ~globals:["f"] (hdr ^ "((_ (a b ...) ...) (f b ... ...))"))) []);
  Run.register "macro: escape does not count" (fun () ->
    Run.eq (c "((_ x ...) (do (... ...) x ...))") [];
    Run.eq (c "((_ x ...) (do (... ...) x))") ["expand/ellipsis-depth"]);
  Run.register "macro: fields, literals, types not unbound" (fun () ->
    Run.eq (c "((_ r) (do (. r f) {x 1} true (: r int)))") [];
    Run.eq (c "((_ k v ...) {k v ...})") []);
  Run.register "macro: brace key is depth-checked" (fun () ->
    Run.eq (c "((_ k ...) {k 1})") ["expand/ellipsis-depth"]);
  Run.register "macro: tail pattern" (fun () ->
    match parse (hdr ^ "((_ a ... z) (do a ... z)))") with
    | Ok m -> (match m.clauses with
        | [{ pat = PList (Paren, [Single PWild; Ellipsis (PVar ("a", None)); Single (PVar ("z", None))]); _ }] -> ()
        | _ -> failwith "pat")
    | Error _ -> failwith "parse");
  Run.register "macro: keyword in pattern is atom" (fun () ->
    match parse (hdr ^ "((_ :k a) a))") with
    | Ok m -> (match m.clauses with
        | [{ pat = PList (Paren, [_; Single (PAtom (Ident, ":k")); Single (PVar ("a", None))]); _ }] -> ()
        | _ -> failwith "pat")
    | Error _ -> failwith "parse");
  Run.register "macro: duplicate usage, empty clauses, bad literals, valueless usage" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"d\"\n :usage \"e\" ((_) 1))")) ["expand/bad-shape"];
    (match parse "(defmacro m :usage \"d\"\n :usage \"e\" ((_) 1))" with
     | Error [d] -> Run.eq d.primary.span.start.line 2
     | _ -> failwith "one diag");
    Run.eq (codes (parse "(defmacro m :usage \"u\")")) ["expand/bad-shape"];
    Run.eq (codes (parse "(defmacro m :usage \"u\" :literals foo ((_) 1))")) ["expand/bad-shape"];
    (* a keyword with no value is bad-shape only (plus the empty-clauses bad-shape); no missing-usage *)
    Run.eq (codes (parse "(defmacro m :usage)")) ["expand/bad-shape"; "expand/bad-shape"]);

  Run.register "macro: usage mismatch" (fun () ->
  let vu s = match parse s with Ok m -> Nl.Mmatch.validate_usage m | Error _ -> failwith "parse" in
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m)\" ((_ x) x))")) ["expand/usage-mismatch"];
  (* the usage is exactly one form: a second form or trailing prose is usage-shape *)
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m 1) (m 2)\" ((_ x) x))")) ["expand/usage-shape"];
  (match vu "(defmacro m :usage \"(m 1) where x is anything\" ((_ x) x))" with
   | [ d ] -> Run.eq d.code "expand/usage-shape"; Run.eq d.message ":usage of macro `m` is one form; `where x is anything` follows it"
   | _ -> failwith "one diag");
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m 1) ; why\" ((_ x) x))")) ["expand/usage-shape"];
  (match vu ("(defmacro m :usage \"(m 1) " ^ String.concat " " (List.init 60 (fun _ -> "prose")) ^ "\" ((_ x) x))") with
   | [ d ] ->
       Run.eq d.code "expand/usage-shape";
       Run.eq ~show:string_of_int (min 160 (String.length d.message)) (String.length d.message);
       Run.contains d.message ":usage of macro `m` is one form; `prose prose"
   | _ -> failwith "one diag");
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"x (m 1)\" ((_ x) x))")) ["expand/usage-mismatch"];
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m 1\" ((_ x) x))")) ["expand/usage-mismatch"];
  (* `...` atoms are stripped: one instance stands for the repetition *)
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m [a ...] (s (on e) ...) ...)\" ((_ [x ...] (s (on y) ...) ...) 1))")) [];
  Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(m 1)\" ((_ x) x))")) []
  );
  Run.register "macro: usage head must be macro name" (fun () ->
    let vu s = match parse s with Ok m -> Nl.Mmatch.validate_usage m | Error _ -> failwith "parse" in
    Run.eq (List.map Nl.Diag.code (vu "(defmacro m :usage \"(other 1)\" ((_ x) x))")) ["expand/usage-mismatch"]);
  Run.register "macro: duplicate pattern variable" (fun () ->
    Run.eq (codes (parse "(defmacro m :usage \"(m 1 2)\" ((_ x x) x))")) ["expand/bad-shape"])
