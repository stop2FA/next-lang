let sx s = (List.hd (Nl.Reader.read_string ~file:"t" s).tops).form
let m = Nl.Mmatch.match_clause ~literals:[] ~same_binding:(fun _ _ -> true)
let pat s = match Nl.Macro.parse ~known_globals:[] (List.hd (Nl.Reader.read_string ~file:"t" ("(defmacro m :usage \"(m)\" (" ^ s ^ " 0))")).tops) with
  | Ok mc -> (List.hd mc.clauses).pat | Error _ -> failwith "pat"
let show = Nl.Sexp.to_string
let init () =
  Run.register "mmatch: ellipsis binds many" (fun () ->
    match m (pat "(_ test body rest ...)") (sx "(when c a b d)") with
    | Ok env -> (match List.assoc "rest" env with Many [One b; One d] -> Run.eq (show b) "b"; Run.eq (show d) "d" | _ -> failwith "rest")
    | Error _ -> failwith "nomatch");
  Run.register "mmatch: bracket kind is significant" (fun () ->
    Run.eq (Result.is_ok (m (pat "(_ [x ...])") (sx "(m (a b))"))) false;
    Run.eq (Result.is_ok (m (pat "(_ [x ...])") (sx "(m [a b])"))) true);
  Run.register "mmatch: bracket mismatch message" (fun () ->
    match m (pat "(_ [x ...])") (sx "(m (a b))") with
    | Error mm -> Run.eq mm.arg_index 1; Run.eq mm.expected "[...] list"; Run.eq (Option.map show mm.found) (Some "(a b)")
    | Ok _ -> failwith "should fail");
  Run.register "mmatch: arity mismatch" (fun () ->
    match m (pat "(_ a b c)") (sx "(m 1 2)") with
    | Error mm -> Run.eq mm.arg_index 0; Run.eq mm.expected "3 arguments"
    | Ok _ -> failwith "should fail");
  Run.register "mmatch: fragment ident rejects list" (fun () ->
    match m (pat "(_ x:ident)") (sx "(m (f x))") with
    | Error mm -> Run.eq mm.arg_index 1; Run.eq mm.expected ":ident"
    | Ok _ -> failwith "should fail");
  Run.register "mmatch: fragment mismatch index" (fun () ->
    match m (pat "(_ a x:ident)") (sx "(m 1 (f x))") with
    | Error mm -> Run.eq mm.arg_index 2; Run.eq mm.expected ":ident"
    | Ok _ -> failwith "should fail");
  Run.register "mmatch: expr fragment rejects definitions" (fun () ->
    Run.eq (Result.is_ok (m (pat "(_ e:expr)") (sx "(m (fn f () 1))"))) false;
    Run.eq (Result.is_ok (m (pat "(_ e:expr)") (sx "(m (f 1))"))) true);
  Run.register "mmatch: tail after ellipsis" (fun () ->
    match m (pat "(_ a ... z)") (sx "(m 1 2 3)") with
    | Ok env -> Run.eq (show (match List.assoc "z" env with One z -> z | _ -> failwith "z")) "3"
    | Error _ -> failwith "nomatch");
  Run.register "mmatch: instantiate with nested ellipsis and marks" (fun () ->
    match m (pat "(_ (s (on e t) ...) ...)") (sx "(m (Red (on Timer Green) (on Fault Red)) (Green (on Timer Red)))") with
    | Ok env ->
      let out = Nl.Mmatch.instantiate env ~mark:1 (sx "(match (tuple st ev) ((tuple s e) t) ... ... (_ st))") in
      Run.eq (show out) "(match#1 (tuple#1 st#1 ev#1) ((tuple#1 Red Timer) Green) ((tuple#1 Red Fault) Red) ((tuple#1 Green Timer) Red) (_#1 st#1))"
    | Error _ -> failwith "nomatch");
  Run.register "mmatch: escape" (fun () ->
    Run.eq (show (Nl.Mmatch.instantiate [] ~mark:2 (sx "(a (... ...))"))) "(a#2 ...)");
  Run.register "mmatch: ellipsis length mismatch raises" (fun () ->
    match m (pat "(_ (a ...) (b ...))") (sx "(m (1 2) (3))") with
    | Ok env -> Run.fails (fun () -> Nl.Mmatch.instantiate env ~mark:1 (sx "((a b) ...)"))
    | Error _ -> failwith "nomatch");
  Run.register "mmatch: one-bound var replicated under ellipsis" (fun () ->
    match m (pat "(_ k a ...)") (sx "(m z 1 2)") with
    | Ok env -> Run.eq (show (Nl.Mmatch.instantiate env ~mark:1 (sx "((k a) ...)"))) "((z 1) (z 2))"
    | Error _ -> failwith "nomatch");
  Run.register "mmatch: literal needs same_binding" (fun () ->
    let p = match Nl.Macro.parse ~known_globals:[] (List.hd (Nl.Reader.read_string ~file:"t" "(defmacro m :usage \"(m)\" :literals (on) ((_ on x) x))").tops) with
      | Ok mc -> (List.hd mc.clauses).pat | Error _ -> failwith "pat" in
    Run.eq (Result.is_ok (Nl.Mmatch.match_clause ~literals:["on"] ~same_binding:(fun _ _ -> false) p (sx "(m on 1)"))) false;
    Run.eq (Result.is_ok (Nl.Mmatch.match_clause ~literals:["on"] ~same_binding:(fun _ _ -> true) p (sx "(m on 1)"))) true);
  Run.register "mmatch: empty ellipsis with tail" (fun () ->
    (match m (pat "(_ a ... z)") (sx "(m 1)") with
    | Ok env -> (match List.assoc "a" env with Many [] -> () | _ -> failwith "a"); Run.eq (show (match List.assoc "z" env with One z -> z | _ -> failwith "z")) "1"
    | Error _ -> failwith "nomatch");
    match m (pat "(_ a ... z)") (sx "(m)") with
    | Error mm -> Run.eq mm.arg_index 0
    | Ok _ -> failwith "should fail");
  Run.register "mmatch: type block pat fragments" (fun () ->
    let ok p s = Result.is_ok (m (pat p) (sx s)) in
    Run.eq (ok "(_ t:type)" "(m int)") true; Run.eq (ok "(_ t:type)" "(m {a b})") true; Run.eq (ok "(_ t:type)" "(m 3)") false;
    Run.eq (ok "(_ b:block)" "(m (do 1))") true; Run.eq (ok "(_ b:block)" "(m (f 1))") false;
    Run.eq (ok "(_ p:pat)" "(m 3)") true);
  Run.register "mmatch: non-ident atoms unmarked" (fun () ->
    Run.eq (show (Nl.Mmatch.instantiate [] ~mark:3 (sx "(f 1 \"s\")"))) "(f#3 1 \"s\")");
  Run.register "mmatch: no repeating variable raises" (fun () ->
    Run.fails (fun () -> Nl.Mmatch.instantiate [] ~mark:1 (sx "(a ...)")))
