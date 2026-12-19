let expand s =
  let r = Nl.Reader.read_string ~file:"t" s in
  Nl.Expand.expand_program ~file:"t.nl" ~known_globals:[ "find"; "use" ] ~module_name:"T" r.tops

let swap =
  "(defmacro swap! :usage \"(swap! a b)\" ((_ a b) (let ((tmp (deref a))) (do (set! a (deref b)) (set! b tmp)))))\n\
   (val v : unit (let ((tmp (ref 1)) (other (ref 2))) (swap! tmp other)))"

let aif =
  "(defmacro aif :usage \"(aif c then else)\" ((_ c then else) (let ((it c)) (if it then else))))\n\
   (val v : int (aif (find 1) (use it) 0))"

let show ?raw src = Nl.Show.program ?raw (expand src).tops

let init () =
  Run.register "show: swap! keeps only the binder mark" (fun () ->
    Run.eq (show swap)
      (Ok "(val v : unit\n  (let ((tmp (ref 1))\n        (other (ref 2)))\n    (let ((tmp#1 (deref tmp))) (do (set! tmp (deref other)) (set! other tmp#1)))))\n"));
  Run.register "show: aif it#1 invisible to (use it)" (fun () ->
    Run.eq (show aif)
      (Ok "(val v : int\n  (let ((it#1 (find 1))) (if it#1 (use it) 0)))\n"));
  Run.register "show: --raw collision is expand/hygiene-capture" (fun () ->
    match show ~raw:true swap with
    | Error d -> Run.eq (Nl.Diag.code d) "expand/hygiene-capture"
    | Ok _ -> failwith "expected a collision");
  Run.register "show: --raw captures a free user reference (aif)" (fun () ->
    match show ~raw:true aif with
    | Error d -> Run.eq (Nl.Diag.code d) "expand/hygiene-capture"
    | Ok _ -> failwith "expected a capture of the user's `it`");
  Run.register "show: --raw ok when nothing is captured" (fun () ->
    Run.eq (show ~raw:true (String.concat "" [ String.sub aif 0 (String.index aif '\n' + 1); "(val v : int (aif (find 1) (use 2) 0))" ]))
      (Ok "(val v : int\n  (let ((it (find 1))) (if it (use 2) 0)))\n"))
