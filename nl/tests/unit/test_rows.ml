(* Error rows. *)

let rec_ = Run.register

let init () =
  rec_ "rows: parse-port (11 §9 b) is clean with coercions" (fun () ->
    let src = Run.read "examples/parse-port.nl" in
    Run.eq (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [_; _; Nl.Tast.TFn [{ body = { e = LetQ { binds = [(_, _, Some _); (_, _, Some _)]; _ }; _ }; _ }]] -> ()
    | _ -> failwith "no coercions recorded");
  (* a tag repeated with two payloads in one annotation is a diagnostic, not an ICE *)
  rec_ "rows: a repeated tag in one annotation" (fun () ->
    Run.eq ~show:(String.concat ",") (Testlib.codes "(fn f ((n : int)) : (result int (| A (A int))) (Error A))") ["error/row-payload-mismatch"];
    Run.eq ~show:(String.concat ",") (Testlib.codes "(val v : (result int (| A (A int))) (Error A))") ["error/row-payload-mismatch"];
    Run.eq ~show:(String.concat ",") (Testlib.codes "(fn g ((x : (result int (| (B string) (B int))))) : int 0)") ["error/row-payload-mismatch"]);
  (* two closed rows joined with no expectation *)
  rec_ "rows: a join of two closed rows suggests the union row" (fun () ->
    let pre = "(fn fa ((n : int)) : (result int (| A)) (if (> n 0) (Ok n) (Error A)))\n(fn fb ((n : int)) : (result int (| B)) (if (> n 1) (Ok n) (Error B)))\n" in
    let titles src = List.concat_map (fun (d : Nl.Diag.t) -> List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) (Testlib.diags (pre ^ src)) in
    Run.eq ~show:(String.concat ",") (titles "(fn j ((n : int)) : (result int (| A B)) (let ((r (if (> n 3) (fa n) (fb n)))) r))")
      ["annotate the binding with the union row (result int (| A B))"];
    Run.eq ~show:(String.concat ",") (titles "(fn k ((n : int)) : int (let ((r [(fa n) (fb n)])) 0))")
      ["annotate the binding with the union row (result int (| A B))"]);
  rec_ "rows: open in sig" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((n : int)) : (result int (| A)) (if (> n 0) (Error A) (Error (B n))))") in
    Run.eq d.code "error/row-open-in-sig";
    Run.eq (List.exists (fun f -> f.Nl.Diag.applicability = Nl.Diag.Machine) d.fixes) true);
  rec_ "rows: payload mismatch" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : (result int (| (A int))) (Error (A n)))\n(fn g ((s : string)) : (result int (| (A string))) (Error (A s)))")
      ["error/row-payload-mismatch"]);
  rec_ "rows: ctor clash" (fun () ->
    Run.eq (Testlib.codes "(type t (| NotFound))\n(fn f ((n : int)) : (result int (| NotFound)) (Error NotFound))") ["error/ctor-clash"]);
  rec_ "rows: unused tag warns" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : (result int (| A B)) (Error A))") ["error/unused-tag"]);
  rec_ "rows: function values not widened" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : (result int (| A)) (Error A))\n(val g : (-> int (result int (| A B))) f)") ["type/mismatch"]);
  rec_ "rows: string row strict" (fun () ->
    Run.eq (Testlib.codes ~strict:true "(fn f ((n : int)) : (result int string) (Error \"x\"))") ["error/string-row"]);
  rec_ "rows: fail macro" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : (result int (| (Bad int))) (fail Bad n))") [])

(* ---------- catch-all forwarding, let? over open and closed rows, widening ---------- *)

let show = String.concat ","

let find_src =
  "(fn find ((k : int)) : (result int (| NotFound (Bad int)))\n\
  \  (if (= k 0) (Error NotFound) (if (< k 0) (Error (Bad k)) (Ok k))))\n"

let rec clauses_of (e : Nl.Tast.expr) =
  match e.e with Match (_, cls) -> Some cls | Coerce (x, _) -> clauses_of x | _ -> None

let init () =
  init ();
  rec_ "rows: catch-all binds the remaining row and forwards it" (fun () ->
    let src =
      find_src
      ^ "(fn g ((k : int)) : (result int (| (Bad int)))\n\
        \  (match (find k) ((Ok v) (Ok v)) ((Error NotFound) (Ok 0)) ((Error e) (Error e))))"
    in
    Run.eq ~show (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ _; Nl.Tast.TFn [ g ] ] -> (
        match clauses_of g.body with
        | Some [ _; _; c ] ->
            Run.eq c.remaining_row (Some [ "Bad" ]);
            (* equal rows: the forward is not coerced *)
            (match c.body.e with Coerce _ -> failwith "unexpected coercion" | _ -> ())
        | _ -> failwith "match shape")
    | _ -> failwith "tops");
  rec_ "rows: forwarded remaining row widens into a larger declared row" (fun () ->
    let src =
      find_src
      ^ "(fn g ((k : int)) : (result int (| (Bad int) Other))\n\
        \  (match (find k) ((Ok v) (Ok v)) ((Error NotFound) (Error Other)) ((Error e) (Error e))))"
    in
    Run.eq ~show (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ _; Nl.Tast.TFn [ g ] ] -> (
        match clauses_of g.body with
        | Some [ _; _; c ] -> (
            Run.eq c.remaining_row (Some [ "Bad" ]);
            match c.body.e with
            | Coerce (_, r) -> Run.eq (List.map fst (Nl.Ty.row_tags r)) [ "Bad"; "Other" ]
            | _ -> failwith "expected a coercion")
        | _ -> failwith "match shape")
    | _ -> failwith "tops");
  rec_ "rows: forwarding the full row past a handled tag is rejected" (fun () ->
    let src =
      find_src
      ^ "(fn g ((k : int)) : (result int (| (Bad int)))\n\
        \  (match (find k) ((Ok v) (Ok v)) ((Error e) (Error e))))"
    in
    Run.eq ~show (Testlib.codes src) [ "type/mismatch" ]);
  rec_ "rows: tag pattern absent from a closed row" (fun () ->
    let src =
      find_src
      ^ "(fn g ((k : int)) : int\n\
        \  (match (find k) ((Ok v) v) ((Error Missing) 0) ((Error _) 1)))"
    in
    Run.eq ~show (Testlib.codes src) [ "type/mismatch" ]);
  rec_ "rows: let? mixing an open and a closed operand" (fun () ->
    let src =
      "(fn p ((s : string)) : (result int (| (BadInt string)))\n\
      \  (match (Int.of_string? s) ((Some n) (Ok n)) (None (Error (BadInt s)))))\n\
       (fn q ((s : string)) : (result int (| (BadInt string) Neg))\n\
      \  (let? ((n (p s))\n\
      \         (m (if (< n 0) (Error Neg) (Ok n))))\n\
      \    (Ok m)))"
    in
    Run.eq ~show (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ _; Nl.Tast.TFn [ { body = { e = LetQ { binds = [ (_, _, Some r); (_, _, None) ]; _ }; _ }; _ } ] ] ->
        Run.eq (List.map fst (Nl.Ty.row_tags r)) [ "BadInt"; "Neg" ]
    | _ -> failwith "expected a coercion on the closed operand only");
  rec_ "rows: let? without an expected row is finalised after the definition" (fun () ->
    let src =
      "(fn a ((s : string)) : (result int (| A)) (Error A))\n\
       (fn b ((s : string)) : (result int (| B)) (Error B))\n\
       (fn c ((s : string)) : int\n\
      \  (match (let? ((x (a s)) (y (b s))) (Ok (+ x y))) ((Ok v) v) ((Error _) 0)))"
    in
    Run.eq ~show (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ _; _; Nl.Tast.TFn [ { body = { e = Match ({ e = LetQ { binds = [ (_, _, Some r1); (_, _, Some r2) ]; _ }; _ }, _); _ }; _ } ] ] ->
        Run.eq (List.map fst (Nl.Ty.row_tags r1)) [ "A"; "B" ];
        Run.eq (Nl.Ty.is_closed_row (Nl.Ty.TRow r2)) true
    | _ -> failwith "expected coercions on both operands");
  rec_ "rows: open-in-sig fix is the union row" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((n : int)) : (result int (| A)) (if (> n 0) (Error A) (Error (B n))))") in
    match d.fixes with
    | [ { applicability = Machine; edits = [ Replace { replace; path; _ } ]; _ } ] ->
        Run.eq replace "(| A (B int))";
        Run.eq path [ 0; 4; 2 ]
    | _ -> failwith "fix shape");
  rec_ "rows: one tag, int then string, across two functions" (fun () ->
    let ds =
      Testlib.diags
        "(fn f ((n : int)) : (result int (| (Oops int))) (Error (Oops n)))\n\
         (fn h ((s : string)) : int (match (if (= s \"\") (Error (Oops s)) (Ok 1)) ((Ok v) v) ((Error _) 0)))"
    in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "error/row-payload-mismatch" ];
    let d = List.hd ds in
    Run.contains d.message "Oops";
    Run.contains d.message "int";
    Run.contains d.message "string");
  rec_ "rows: call result widened into the declared row" (fun () ->
    let src =
      "(fn a ((s : string)) : (result int (| A)) (Error A))\n\
       (fn b ((s : string)) : (result int (| A B)) (if (= s \"\") (Error B) (a s)))"
    in
    Run.eq ~show (Testlib.codes src) [];
    match fst (Testlib.check src) with
    | [ _; Nl.Tast.TFn [ { body = { e = If (_, _, { e = Coerce _; _ }); _ }; _ } ] ] -> ()
    | _ -> failwith "expected a coercion on the call")

(* ---------- open-in-sig diagnostics, result-typed field access ---------- *)

let init () =
  init ();
  rec_ "rows: open in sig is one diagnostic per definition with the full union" (fun () ->
    let ds =
      Testlib.diags
        "(fn f ((n : int)) : (result int (| A)) (if (> n 0) (Error (B n)) (if (> n 1) (Error C) (Error A))))"
    in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "error/row-open-in-sig" ];
    match (List.hd ds).fixes with
    | [ { applicability = Machine; edits = [ Replace { replace; path; _ } ]; _ } ] ->
        Run.eq ~show:Fun.id replace "(| A (B int) C)";
        Run.eq path [ 0; 4; 2 ]
    | _ -> failwith "fix shape");
  rec_ "rows: a result-typed field access produces its row's tags" (fun () ->
    Run.eq ~show
      (Testlib.codes
         "(type r (record (res : (result int (| A B)))))\n(fn f ((x : r)) : (result int (| A B)) (. x res))")
      [])
