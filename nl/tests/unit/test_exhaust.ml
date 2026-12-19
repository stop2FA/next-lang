(* Exhaustiveness, redundancy and row subtraction. *)

let g2 = "(fn g ((n : int)) : (result int (| NotFound (Invalid string))) (match n (0 (Error NotFound)) (1 (Error (Invalid \"x\"))) (_ (Ok n))))\n"
let g3 = "(fn g ((n : int)) : (result int (| NotFound (Invalid string) (Bad int))) (match n (0 (Error NotFound)) (1 (Error (Invalid \"x\"))) (2 (Error (Bad n))) (_ (Ok n))))\n"
let g1 = "(fn g ((n : int)) : (result int (| NotFound)) (if (= n 0) (Error NotFound) (Ok n)))\n"
let shape = "(type shape (| (Circle float) (Rect float float) (Tri float float float) Empty))\n"
let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let str = Run.eq ~show:(fun s -> s)
let ostr = Run.eq ~show:(function Some s -> s | None -> "None")
let ints = Run.eq ~show:(fun l -> "[" ^ String.concat "; " (List.map string_of_int l) ^ "]")

let init () =
  Run.register "exhaust: missing ctors with fix" (fun () ->
    let d = List.hd (Testlib.diags "(type shape (| (Circle float) (Rect float float) (Tri float float float) Empty))\n(fn f ((s : shape)) : int (match s ((Circle _) 1) ((Rect _ _) 2)))") in
    Run.eq d.code "total/nonexhaustive";
    Run.eq d.missing ["(Tri _ _ _)"; "Empty"];
    (match (List.hd d.fixes).edits with [Insert_after { insert_after; path; _ }] ->
       Run.eq insert_after "((Tri _ _ _) (todo \"Tri\")) (Empty (todo \"Empty\"))"; ints path [1;5;3]
     | _ -> failwith "edit"));
  Run.register "exhaust: redundant arm" (fun () ->
    Run.eq (Testlib.codes "(fn f ((b : bool)) : int (match b (true 1) (false 0) (_ 2)))") ["total/redundant-arm"]);
  Run.register "exhaust: guards do not count" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : int (match n (x (when (> x 0)) 1)))") ["total/nonexhaustive"]);
  Run.register "exhaust: ints need wildcard" (fun () ->
    Run.eq (Testlib.codes "(fn f ((n : int)) : int (match n (0 1) (1 2)))") ["total/nonexhaustive"]);
  Run.register "exhaust: nested list and tuple" (fun () ->
    Run.eq (Testlib.codes "(fn f ((l : (list (tuple int int)))) : int (match l ([] 0) ((:: (tuple a b) t) (+ a b))))") []);
  Run.register "exhaust: row nonexhaustive and subtraction" (fun () ->
    let d = List.hd (Testlib.diags (g2 ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error NotFound) 0)))")) in
    Run.eq d.code "error/row-nonexhaustive"; Run.eq d.missing ["(Error (Invalid _))"];
    Run.eq (Testlib.codes (g3 ^ "(fn f ((n : int)) : (result int (| (Invalid string) (Bad int))) (match (g n) ((Ok v) (Ok v)) ((Error NotFound) (Ok 0)) ((Error e) (Error e))))")) [];
    Run.eq (Testlib.codes (g1 ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error NotFound) 0) ((Error e) 1)))")) ["total/redundant-arm"]);
  (* the 10 §6 example shapes *)
  Run.register "exhaust: nonexhaustive message, expected, actual, secondary, fixes" (fun () ->
    let d = List.hd (Testlib.diags (shape ^ "(fn f ((s : shape)) : int (match s ((Circle _) 1) ((Rect _ _) 2)))")) in
    str d.message "match on shape misses 2 cases";
    ostr d.expected (Some "shape");
    ostr d.actual (Some "(Circle _) | (Rect _ _)");
    ints d.primary.path [1; 5];
    (match d.secondary with [ (si, l) ] -> Run.eq l "type shape declared here"; Run.eq si.path [0] | _ -> failwith "secondary");
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add arms for Tri and Empty"; "add wildcard"];
    Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.applicability) d.fixes) [Nl.Diag.Machine; Nl.Diag.Maybe];
    match (List.nth d.fixes 1).edits with
    | [Insert_after { insert_after; path; _ }] -> Run.eq insert_after "(_ (todo \"rest\"))"; ints path [1; 5; 3]
    | _ -> failwith "wildcard edit");
  Run.register "exhaust: singular case, infinite type offers only the wildcard" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((n : int)) : int (match n (0 1) (1 2)))") in
    str d.message "match on int misses 1 case";
    Run.eq d.missing ["_"];
    Run.eq d.secondary [];
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add wildcard"]);
  Run.register "exhaust: nested witnesses" (fun () ->
    let d = List.hd (Testlib.diags (shape ^ "(fn f ((s : (option shape))) : int (match s (None 0) ((Some (Circle _)) 1) ((Some (Rect _ _)) 2) ((Some Empty) 3)))")) in
    strs d.missing ["(Some (Tri _ _ _))"];
    Run.eq (List.hd d.fixes).title "add arm for Tri";
    let d = List.hd (Testlib.diags "(fn f ((p : (tuple bool (list int)))) : int (match p ((tuple true _) 0) ((tuple false []) 1)))") in
    strs d.missing ["(tuple false (:: _ _))"];
    strs (Testlib.codes "(fn f ((p : (tuple bool (list int)))) : int (match p ((tuple true _) 0) ((tuple false []) 1) ((tuple false (:: _ _)) 2)))") []);
  Run.register "exhaust: redundant arm span, message and delete fix" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((b : bool)) : int (match b (true 1) (false 0) (_ 2)))") in
    str d.message "arm 3 is unreachable";
    ints d.primary.path [0; 5; 4];
    (match d.fixes with
     | [ { applicability = Machine; edits = [ Delete { path; _ } ]; _ } ] -> ints path [0; 5; 4]
     | _ -> failwith "delete fix");
    (* a guarded arm after a covering arm is redundant; or-patterns count as a whole *)
    strs (Testlib.codes "(fn f ((n : int)) : int (match n (_ 0) (x (when (> x 0)) 1)))") ["total/redundant-arm"];
    strs (Testlib.codes "(fn f ((b : bool)) : int (match b ((or true false) 0)))") [];
    strs (Testlib.codes "(fn f ((b : bool)) : int (match b ((or true false) 0) (true 1)))") ["total/redundant-arm"]);
  Run.register "exhaust: both diagnostics, ordered by offset" (fun () ->
    strs (Testlib.codes (shape ^ "(fn f ((s : shape)) : int (match s ((Circle _) 1) ((Circle _) 2)))"))
      ["total/nonexhaustive"; "total/redundant-arm"]);
  (* Ty.to_string and view_row order tags by name, so (Invalid _) precedes NotFound *)
  Run.register "exhaust: row-nonexhaustive shape (10 §6)" (fun () ->
    let d = List.hd (Testlib.diags (g2 ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error NotFound) 0)))")) in
    str d.message "match on (result int (| (Invalid string) NotFound)) leaves (Invalid _) unhandled";
    ostr d.expected (Some "(Error (Invalid _)) | (Error NotFound)");
    ostr d.actual (Some "(Error NotFound)");
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add arm for Invalid"; "forward the remaining row"];
    (match d.fixes with
     | [ { edits = [ Insert_after { insert_after = a; _ } ]; applicability = Machine; _ };
         { edits = [ Insert_after { insert_after = b; _ } ]; applicability = Maybe; _ } ] ->
         str a "((Error (Invalid _)) (todo \"Invalid\"))"; str b "((Error e) (Error e))"
     | _ -> failwith "row fixes");
    (* a missing (Ok _) makes it a plain nonexhaustive match *)
    let d = List.hd (Testlib.diags (g2 ^ "(fn f ((n : int)) : int (match (g n) ((Error NotFound) 0)))")) in
    Run.eq d.code "total/nonexhaustive";
    strs d.missing ["(Ok _)"; "(Error (Invalid _))"]);
  Run.register "exhaust: catch-all binds the remaining row" (fun () ->
    let src = g3 ^ "(fn f ((n : int)) : (result int (| (Invalid string) (Bad int))) (match (g n) ((Ok v) (Ok v)) ((Error NotFound) (Ok 0)) ((Error e) (Error e))))" in
    match fst (Testlib.check src) with
    | [ _; Nl.Tast.TFn [ { body = { e = Match (_, [ _; { remaining_row = None; _ }; { remaining_row = Some r; _ } ]); _ }; _ } ] ] ->
        strs r ["Bad"; "Invalid"]
    | _ -> failwith "remaining_row");
  Run.register "exhaust: remaining_tags keeps row order" (fun () ->
    let row = { Nl.Ty.tags = [ ("A", None); ("B", Some Nl.Ty.int_); ("C", None) ]; rest = Closed } in
    strs (Nl.Exhaust.remaining_tags row ~handled:[ "B" ]) ["A"; "C"];
    strs (Nl.Exhaust.remaining_tags row ~handled:[ "A"; "B"; "C" ]) []);
  (* a match on a row still open when its clauses are typed is judged after the
     definition's rows are closed, so a catch-all over nothing is redundant as on a closed row *)
  Run.register "exhaust: an open row is judged once the definition closes it" (fun () ->
    let f arms = "(fn f ((n : int)) : int (let ((r (if (> n 0) (Error A) (Ok n)))) (match r ((Ok v) v) " ^ arms ^ ")))" in
    strs (Testlib.codes (f "((Error A) 0)")) [];
    strs (Testlib.codes (f "((Error A) 0) ((Error e) 1)")) ["total/redundant-arm"];
    let g = "(fn g ((n : int)) : int (let ((r (ref (Error A)))) (do (set! r (Error B)) (match (deref r) ((Ok v) v) ((Error A) 0) "
    in
    strs (Testlib.codes (g ^ "((Error e) 1)))))")) [];
    strs (Testlib.codes (g ^ "))))")) ["error/row-nonexhaustive"]);
  (* tuple payloads, witness labels, guarded arms, nested erroneous matches *)
  Run.register "exhaust: a single tuple payload is not a cover for the whole tag" (fun () ->
    let gp = "(fn g ((n : int)) : (result int (| (P (tuple int int)))) (if (= n 0) (Error (P (tuple n n))) (Ok n)))\n" in
    let d = List.hd (Testlib.diags (gp ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error (P (tuple 0 _))) 0)))")) in
    str d.code "error/row-nonexhaustive";
    strs d.missing ["(Error (P _ _))"];
    strs (Testlib.codes (gp ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error (P (tuple _ _))) 0)))")) [];
    strs (Testlib.codes (gp ^ "(fn f ((n : int)) : int (match (g n) ((Ok v) v) ((Error (P (tuple 0 _))) 0) ((Error (P (tuple _ _))) 1)))")) []);
  (* a tuple or :: witness is labelled with its full text *)
  Run.register "exhaust: tuple and cons witnesses label their fix with the witness" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((p : (tuple bool bool))) : int (match p ((tuple true _) 1) ((tuple _ true) 2)))") in
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add arm for (tuple false false)"; "add wildcard"];
    let d = List.hd (Testlib.diags "(fn g ((l : (list bool))) : int (match l ([] 0) ((:: true _) 1)))") in
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add arm for (:: false _)"; "add wildcard"]);
  Run.register "exhaust: only guarded arms on a finite type enumerate its constructors" (fun () ->
    let d = List.hd (Testlib.diags "(fn f ((b : bool)) : int (match b (true (when (> 1 0)) 1)))") in
    strs d.missing ["true"; "false"];
    strs (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["add arms for true and false"; "add wildcard"]);
  Run.register "exhaust: an erroneous inner match does not silence the outer one" (fun () ->
    strs (Testlib.codes "(fn f ((b : bool)) : int (match (match b (true 1)) (0 1)))") ["total/nonexhaustive"; "total/nonexhaustive"];
    strs (Testlib.codes "(fn f ((b : bool)) : int (match zz (0 1)))") ["type/unbound"])
