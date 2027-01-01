(* The send requirements of 07 §6, §9 and §13, checked through the
   Driver with refinement off. *)
open Nl

let send_diags src =
  let _, ds = Driver.check_source ~file:"test.nl" src in
  List.filter (fun d -> Diag.phase d = "send") ds

let codes src = List.map Diag.code (send_diags src)
let show_codes l = "[" ^ String.concat "; " l ^ "]"

(* the type errors of [src], to tell a test program that does not type from a send failure *)
let typed src =
  let _, ds = Driver.check_source ~file:"test.nl" src in
  match List.filter (fun d -> Diag.is_error d && Diag.phase d <> "send") ds with
  | [] -> ()
  | d :: _ -> failwith ("not typed: " ^ d.code ^ ": " ^ d.message)

(* A well-formedness diagnostic: a written type is ill-formed. *)
let ill_formed (d : Diag.t) =
  d.code = "send/not-sendable-type" && (try Run.contains d.message "is not well-formed"; true with Failure _ -> false)

(* [src] is rejected by exactly [code]; with [~wf:n], also by n well-formedness diagnostics (a
   program rejected by two rules gets one diagnostic per rule) *)
let only ?wf code src =
  typed src;
  match wf with
  | None ->
      Run.eq ~show:show_codes (codes src) [ code ];
      List.hd (send_diags src)
  | Some n ->
      let w, rest = List.partition ill_formed (send_diags src) in
      Run.eq ~show:string_of_int (List.length w) n;
      Run.eq ~show:show_codes (List.map Diag.code rest) [ code ];
      List.hd rest

let e1 =
  "(fn score ((s : string)) : int (String.length s))\n\
   (fn main ((env : Eio.env)) : unit\n\
  \  (let ((ws [\"alpha\" \"beta\" \"gamma\"])\n\
  \        (total (Par.with_pool env 4\n\
  \                 (lambda ((pool : Par.pool))\n\
  \                   (List.fold_left + 0 (Par.map pool score ws))))))\n\
  \    (Eio.Flow.copy_string (Int.to_string total) (Eio.Stdenv.stdout env))))\n"

let e2 =
  "(fn count-evens ((pool : Par.pool) (xs : (iarray int))) : int\n\
  \  (let ((c (Atomic.make 0)))\n\
  \    (do\n\
  \      (Par.for pool 0 (Iarray.length xs)\n\
  \        (lambda (i) (when (= (mod (Iarray.get! xs i) 2) 0) (Atomic.incr c))))\n\
  \      (Atomic.get c))))\n"

let e3 =
  "(fn expensive ((k : string)) : int (* 2 (String.length k)))\n\
   (fn make-cache ((u : unit)) : (mutex (Hashtbl.t string int))\n\
  \  (Mutex.new (lambda ((u : unit)) (Hashtbl.create 64))))\n\
   (fn lookup-or-compute ((cache : (mutex (Hashtbl.t string int))) (k : string)) : int\n\
  \  (Mutex.with_lock cache\n\
  \    (lambda (tbl)\n\
  \      (match (Hashtbl.find? tbl k)\n\
  \        ((Some v) v)\n\
  \        (None (let ((v (expensive k))) (do (Hashtbl.replace tbl k v) v)))))))\n\
   (fn main ((env : Eio.env)) : unit\n\
  \  (let ((sum (Par.with_pool env 2\n\
  \               (lambda ((pool : Par.pool))\n\
  \                 (let ((c (make-cache ())))\n\
  \                   (parallel pool\n\
  \                     (a (lookup-or-compute c \"x\"))\n\
  \                     (b (lookup-or-compute c \"y\"))\n\
  \                     (+ a b)))))))\n\
  \    (Eio.Flow.copy_string (Int.to_string sum) (Eio.Stdenv.stdout env))))\n"

let e4 =
  "(fn racy ((pool : Par.pool)) : int\n\
  \  (let ((total (ref 0)))\n\
  \    (parallel pool\n\
  \      (a (set! total (+ (deref total) 1)))\n\
  \      (b (set! total (+ (deref total) 1)))\n\
  \      (deref total))))\n"

let e5 =
  "(fn leak ((m : (mutex (Hashtbl.t string int)))) : (Hashtbl.t string int)\n\
  \  (Mutex.with_lock m (lambda (tbl) tbl)))\n"

let e7 =
  "(fn fibers ((u : unit)) : int\n\
  \  (let ((n (ref 0)))\n\
  \    (do\n\
  \      (Eio.Fiber.both (lambda ((u : unit)) (set! n (+ (deref n) 1)))\n\
  \                      (lambda ((u : unit)) (set! n (+ (deref n) 1))))\n\
  \      (deref n))))\n"

let chain =
  "(val cache : (Hashtbl.t string int) (Hashtbl.create 16))\n\
   (fn h ((u : unit)) : int (Hashtbl.length cache))\n\
   (fn g ((u : unit)) : int (h u))\n\
   (fn f ((u : unit)) : int (g u))\n\
   (fn run ((pool : Par.pool)) : (list int) (Par.map pool f [() ()]))\n"

let titles (d : Diag.t) = List.map (fun (f : Diag.fix) -> f.title) d.fixes

let init () =
  Run.register "send: E1, E2, E3 and E7 are accepted" (fun () ->
      List.iter
        (fun (n, src) ->
          typed src;
          match codes src with [] -> () | cs -> failwith (n ^ ": " ^ show_codes cs))
        [ ("E1", e1); ("E2", e2); ("E3", e3); ("E7", e7) ]);
  Run.register "send: (Atomic.make (ref 0)) is send/not-sendable-type" (fun () ->
      ignore (only ~wf:1 "send/not-sendable-type" "(fn f ((u : unit)) : (atomic (ref int)) (Atomic.make (ref 0)))"));
  Run.register "send: (Atomic.make f) with a closed sendable lambda f is accepted" (fun () ->
      let src = "(fn f ((u : unit)) : (atomic (sendable (-> unit int))) (let ((g (lambda ((u : unit)) 1))) (Atomic.make g)))" in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a rigid type variable instantiates (sendable a) as local; a (sendable a) one is sendable" (fun () ->
      let d = only "send/not-sendable-type" "(fn f ((x : a)) : (atomic a) (Atomic.make x))" in
      (* the fix adds (sendable ..) to the parameter's type *)
      (match d.fixes with
      | [ { applicability = Maybe; edits = [ Replace { path = [ 0; 2; 0; 2 ]; replace = "(sendable a)"; _ } ]; _ } ] -> ()
      | _ -> failwith ("fixes: " ^ String.concat "; " (titles d)));
      let src = "(fn f ((x : (sendable a))) : (atomic a) (Atomic.make x))" in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: 07 §13 E5 is send/lock-escape" (fun () ->
      let d = only "send/lock-escape" e5 in
      let edits =
        List.map
          (fun (f : Diag.fix) ->
            if f.applicability <> Maybe then failwith "fix not maybe";
            match f.edits with
            | [ Replace { path; replace; _ } ] -> (path, replace)
            | _ -> failwith "one replace per fix")
          d.fixes
      in
      Run.eq edits [ ([ 0; 5; 2; 2 ], "(Hashtbl.length tbl)"); ([ 0; 5; 2; 2 ], "(Hashtbl.to-list tbl)") ]);
  Run.register "send: the E5 Par.Dls.set variant" (fun () ->
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn leak2 ((m : (mutex (Hashtbl.t string int))) (k : (domain_local (Hashtbl.t string int)))) : unit\n\
           \  (Mutex.with_lock m (lambda (tbl) (Par.Dls.set k tbl))))"));
  Run.register "send: a lambda argument by captures" (fun () ->
      let d =
        only "send/unsendable-capture"
          "(fn bad ((pool : Par.pool) (r : (ref int))) : (Par.promise unit)\n\
          \  (Par.spawn pool (lambda ((u : unit)) (set! r 1))))"
      in
      Run.eq ~show:Fun.id d.message "the closure passed to Par.spawn captures r : (ref int), which is local";
      Run.eq ~show:(Option.value ~default:"-") d.expected (Some "closure of mode sendable");
      Run.eq ~show:(Option.value ~default:"-") d.actual (Some "closure of mode local");
      match d.unsafe_sites with
      | [ (_, "(ref int)", "captured by the closure passed to Par.spawn") ] -> ()
      | _ -> failwith "unsafe_sites");
  Run.register "send: a named argument by mode" (fun () ->
      let d = only "send/local-arrow" chain in
      Run.eq ~show:Fun.id d.message
        "`f` is local: it mentions `g`, which mentions `h`, which mentions `cache : (Hashtbl.t string int)`";
      Run.eq ~show:string_of_int (List.length d.secondary) 3);
  Run.register "send: an Eio item reached from a task" (fun () ->
      let src =
        "(fn now ((c : Eio.clock)) : float (Eio.Time.now c))\n\
         (fn go ((pool : Par.pool) (cs : (list Eio.clock))) : (list float) (Par.map pool now cs))"
      in
      typed src;
      match List.find_opt (fun (d : Diag.t) -> d.code = "send/local-arrow") (send_diags src) with
      | Some d -> Run.contains d.message "Eio.Time.now"
      | None -> failwith ("no send/local-arrow: " ^ show_codes (codes src)));
  Run.register "send: with_pool body capturing env" (fun () ->
      let src =
        "(fn main ((env : Eio.env)) : int\n\
        \  (Par.with_pool env 2\n\
        \    (lambda ((pool : Par.pool)) (do (Eio.Flow.copy_string \"hi\" (Eio.Stdenv.stdout env)) 1))))"
      in
      typed src;
      match List.filter (fun (d : Diag.t) -> d.code = "send/unsendable-capture") (send_diags src) with
      | [ d ] -> if not (List.mem "do IO before and after Par.with_pool" (titles d)) then failwith (String.concat "; " (titles d))
      | _ -> failwith ("codes: " ^ show_codes (codes src)));
  (* 07 §4.2: an Eio call in a lock body hints IO outside the lock, not Par.with_pool *)
  Run.register "send: Eio inside Mutex.with_lock hints IO outside the lock" (fun () ->
      let src =
        "(val cache : (mutex (Hashtbl.t string float)) (Mutex.new (lambda ((_ : unit)) (Hashtbl.create 16))))\n\
         (fn f ((p : Eio.path)) : unit\n\
        \  (Mutex.with_lock cache (lambda (tbl) (Hashtbl.replace tbl \"k\" (Option.value (Eio.Path.mtime? p) 0.0)))))"
      in
      typed src;
      match List.filter (fun (d : Diag.t) -> d.code = "send/unsendable-capture") (send_diags src) with
      | [ d ] ->
          Run.contains d.message "the closure passed to Mutex.with_lock captures";
          Run.eq ~show:(String.concat "; ") (titles d) [ "do IO outside `Mutex.with_lock`; the lock body is sendable" ]
      | _ -> failwith ("codes: " ^ show_codes (codes src)));
  Run.register "send: a partial application through a type variable is local" (fun () ->
      let prog arg =
        "(fn apply ((f : (-> a b)) (x : a)) : b (f x))\n\
         (fn bump ((r : (ref int)) (i : int)) : int (do (set! r (+ (deref r) 1)) i))\n\
         (fn go ((pool : Par.pool)) : int\n\
        \  (let ((r (ref 0))) (do (let ((_ (Par.map pool " ^ arg ^ " [1 2 3]))) ()) (deref r))))\n\
         (fn main ((env : Eio.env)) : unit (let ((_ (Par.with_pool env 2 go))) ()))"
      in
      typed (prog "(apply bump r)");
      (match send_diags (prog "(apply bump r)") with
      | [] -> failwith "accepted: the applied function carries the ref to the pool's domains"
      | _ -> ());
      ignore (only "send/unsendable-capture" (prog "(lambda ((i : int)) (bump r i))"));
      (* a full application through a type variable keeps its mode *)
      Run.eq ~show:show_codes (codes (prog "(apply (lambda ((n : int)) (lambda ((i : int)) (+ n i))) 1)")) [];
      Run.eq ~show:show_codes (codes (prog "(lambda ((i : int)) (+ i 1))")) []);
  Run.register "send: Eio.Flight.get inside Mutex.with_lock is unsendable-capture" (fun () ->
      let src =
        "(val fl : (Eio.Flight.t string int string) (Eio.Flight.make ~cap:4 ()))\n\
         (val m : (mutex int) (Mutex.new (lambda ((_ : unit)) 0)))\n\
         (fn f ((now : Bounded.stamp)) : (result int string)\n\
        \  (Mutex.with_lock m (lambda (n) (Eio.Flight.get fl ~now \"k\" (lambda ((_ : unit)) (Ok 1))))))"
      in
      ignore (only "send/unsendable-capture" src));
  Run.register "send: Eio.Disk.t is sendable, its calls Eio-local" (fun () ->
      let ok =
        "(fn f ((pool : Par.pool) (d : Eio.Disk.t)) : (list int) (Par.map pool (lambda ((x : int)) (let ((_ d)) x)) [1 2]))"
      in
      Run.eq ~show:show_codes (List.filter (fun c -> String.length c >= 4 && String.sub c 0 4 = "send") (codes ok)) [];
      let src =
        "(val m : (mutex int) (Mutex.new (lambda ((_ : unit)) 0)))\n\
         (fn f ((d : Eio.Disk.t)) : (result Bounded.added string)\n\
        \  (Mutex.with_lock m (lambda (n) (Eio.Disk.put d \"k\" \"v\"))))"
      in
      ignore (only "send/unsendable-capture" src));
  (* Instant.t and Duration.t shim to Nl_rt.Time.instant/duration (a Wide.t, not the
     builtin "int"); their grade comes from the prelude's sendable audit *)
  Run.register "send: Instant.t and Duration.t are sendable" (fun () ->
      let ok =
        "(fn f ((pool : Par.pool) (i : Instant.t) (d : Duration.t)) : (list Instant.t)\n\
        \  (Par.map pool (lambda ((x : int)) (Instant.add i (Duration.scale d x))) [1 2]))"
      in
      typed ok;
      Run.eq ~show:show_codes (codes ok) [];
      (* the check has teeth: a ref of an instant captured the same way is local *)
      ignore
        (only "send/unsendable-capture"
           "(fn f ((pool : Par.pool) (i : Instant.t)) : (list Instant.t)\n\
           \  (let ((r (ref i))) (Par.map pool (lambda ((x : int)) (deref r)) [1 2])))"));
  Run.register "send: a Flight of a non-sendable value type is send/not-sendable-type" (fun () ->
      ignore
        (only "send/not-sendable-type"
           "(fn f ((u : unit)) : (Eio.Flight.t string (ref int) string) (Eio.Flight.make ~cap:1 ()))"));
  (* a supplied optional argument is [Some x] in the typed tree, its
     parameter's target the label's inner type; [x] arrives there unwrapped (origins, App) *)
  Run.register "send: a Flight weight capturing a local is send/unsendable-capture" (fun () ->
      let src =
        "(fn mk ((env : Eio.env)) : (Eio.Flight.t string string string)\n\
        \  (let ((mono (Eio.Stdenv.mono-clock env)))\n\
        \    (Eio.Flight.make ~cap:8 ~weight:(lambda ((s : string)) (let ((_ (Eio.Mono.now mono))) (String.length s))) ())))"
      in
      let d = only "send/unsendable-capture" src in
      Run.contains d.message "the closure passed to Eio.Flight.make captures";
      Run.contains d.message "mono : Eio.mono";
      Run.eq ~show:(String.concat "; ") (titles d)
        [ "compute the weight from the value alone: it runs inside the flight's guard, with no IO" ]);
  Run.register "send: a Flight weight written ?weight:(Some ..) is checked the same" (fun () ->
      ignore
        (only "send/unsendable-capture"
           "(fn mk ((env : Eio.env)) : (Eio.Flight.t string string string)\n\
           \  (let ((mono (Eio.Stdenv.mono-clock env)))\n\
           \    (Eio.Flight.make ~cap:8 ?weight:(Some (lambda ((s : string)) (let ((_ (Eio.Mono.now mono))) (String.length s)))) ())))"));
  Run.register "send: a pure Flight weight is accepted" (fun () ->
      let src =
        "(fn mk ((_ : unit)) : (Eio.Flight.t string string string)\n\
        \  (Eio.Flight.make ~cap:8 ~weight:(lambda ((s : string)) (String.length s)) ()))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a Bounded.Cache weight (not sendable) capturing a ref is accepted" (fun () ->
      let src =
        "(fn mk ((_ : unit)) : (Bounded.Cache.t string string)\n\
        \  (let ((r (ref 0)))\n\
        \    (Bounded.Cache.make ~cap:8 ~weight:(lambda (h) (do (set! r (+ (deref r) 1)) (String.length h))) ())))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a Bounded.Cache with an unconstrained weight is accepted" (fun () ->
      let src = "(fn mk ((_ : unit)) : (Bounded.Cache.t string string) (Bounded.Cache.make ~cap:8 ~weight:(lambda (h) (String.length h)) ()))" in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a positional (Some ..) at a sendable option is still checked as an option" (fun () ->
      let d = only "send/not-sendable-type" "(fn f ((u : unit)) : int (let ((a (Atomic.make (Some (ref 0))))) 0))" in
      Run.contains d.message "instantiated with (option (ref int))");
  Run.register "send: a Flight of a non-sendable key type is send/not-sendable-type" (fun () ->
      ignore
        (only "send/not-sendable-type"
           "(fn f ((u : unit)) : (Eio.Flight.t (ref int) int string) (Eio.Flight.make ~cap:1 ()))"));
  Run.register "send: a Flight of a non-sendable error type is send/not-sendable-type" (fun () ->
      ignore
        (only "send/not-sendable-type"
           "(fn f ((u : unit)) : (Eio.Flight.t string int (ref int)) (Eio.Flight.make ~cap:1 ()))"));
  Run.register "send: main calling Flight.get with a sleeping compute is accepted" (fun () ->
      let src =
        "(val fl : (Eio.Flight.t string int string) (Eio.Flight.make ~cap:4 ()))\n\
         (fn main ((env : Eio.env)) : (result int string)\n\
        \  (let ((mono (Eio.Stdenv.mono-clock env)))\n\
        \    (Eio.Flight.get fl ~now:(Eio.Mono.to-stamp (Eio.Mono.now mono)) \"k\"\n\
        \      (lambda ((_ : unit)) (do (Eio.Mono.sleep mono (Duration.of-ms 10)) (Ok 1))))))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a branch result of local type" (fun () ->
      ignore (only "send/not-sendable-type" "(fn f ((pool : Par.pool)) : int (parallel pool (a (ref 0)) (b 1) 0))"));
  Run.register "send: one diagnostic per parallel form" (fun () ->
      let d = only "send/unsendable-capture" e4 in
      Run.eq ~show:Fun.id d.message "parallel branches a and b capture total : (ref int), which is local";
      Run.eq ~show:string_of_int (List.length d.unsafe_sites) 2;
      Run.eq (List.map (fun (_, _, r) -> r) d.unsafe_sites) [ "captured by branch a"; "captured by branch b" ];
      Run.eq d.primary.path [ 0; 5; 2; 2; 1; 1 ];
      Run.eq d.root_cause_id "a27fd6";
      Run.eq (List.map (fun ((s : Diag.span_info), l) -> (s.path, l)) d.secondary)
        [ ([ 0; 5; 1; 0; 0 ], "total bound here with grade local (G-Local)") ];
      Run.eq (List.map (fun (n, t, _, _, _) -> (n, t)) d.env) [ ("total", "(ref int)"); ("pool", "Par.pool") ];
      Run.eq (titles d)
        [ "return values from the branches and combine them in the body";
          "use an atomic: (Atomic.make 0), (Atomic.incr total), (Atomic.get total)" ];
      match (List.hd d.fixes).edits with
      | [ Replace { path = [ 0; 5; 2 ]; replace = "(parallel pool (a 1) (b 1) (+ a b))"; _ } ] -> ()
      | _ -> failwith "the maybe edit");
  Run.register "send: a let-bound helper closure" (fun () ->
      let d =
        only "send/unsendable-capture"
          "(fn f ((pool : Par.pool)) : int\n\
          \  (let ((r (ref 0)) (bump (lambda ((u : unit)) (set! r (+ (deref r) 1)))))\n\
          \    (parallel pool (a (bump ())) (b (bump ())) 0)))"
      in
      Run.contains d.message "bump";
      let src =
        "(fn f ((pool : Par.pool)) : int\n\
        \  (let ((r 0) (bump (lambda ((u : unit)) (+ r 1))))\n\
        \    (parallel pool (a (bump ())) (b (bump ())) (+ a b))))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) []);
  Run.register "send: a closure escaping a lock body" (fun () ->
      ignore
        (only "send/lock-escape"
           "(fn leak3 ((m : (mutex (Hashtbl.t string int)))) : (-> unit int)\n\
           \  (Mutex.with_lock m (lambda (tbl) (lambda ((u : unit)) (Hashtbl.length tbl)))))"));
  Run.register "send: arguments instantiating a variable with incompatible modes are send/mode-mismatch" (fun () ->
      let src =
        "(fn pick ((x : a) (y : a)) : a y)\n\
         (fn add2 ((a : int) (b : int)) : int (+ a b))\n\
         (fn f ((pool : Par.pool)) : int\n\
        \  (let ((g (pick add2 (lambda (x) (lambda (y) (+ x y))))))\n\
        \    (parallel pool (a (g 1 2)) (b 0) (+ a b))))"
      in
      typed src;
      match List.find_opt (fun (d : Diag.t) -> d.code = "send/mode-mismatch") (send_diags src) with
      | Some d -> Run.eq ~show:Fun.id d.message "the arguments instantiate `a` with incompatible modes"
      | None -> failwith ("no send/mode-mismatch: " ^ show_codes (codes src)));
  Run.register "send: unsafe_sendable waives a (sendable a) instantiation at a direct argument" (fun () ->
      let src = "(fn f ((u : unit)) : unit (let ((a (Atomic.make (unsafe_sendable (ref 0) \"single owner\")))) ()))" in
      typed src;
      Run.eq ~show:show_codes (codes src) [])

(* site 1's waiver is per argument, a join failure is a mode
   mismatch, and site 1 is keyed on the callee's Mty (aliases and partial applications). *)
let accepted src =
  typed src;
  Run.eq ~show:show_codes (codes src) []

let has code src =
  typed src;
  if not (List.mem code (codes src)) then failwith ("expected " ^ code ^ " in " ^ show_codes (codes src))

let init_alias_demands () =
  Run.register "send: unsafe_sendable waives only the bindings of its own argument" (fun () ->
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((at : (atomic (ref int))) (old : (ref int))) : bool\n\
           \  (Atomic.compare_and_set at (unsafe_sendable old \"identity only\") (ref 1)))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((at : (atomic (ref int)))) : unit\n  (Atomic.set (unsafe_sendable at \"shared cell\") (ref 1)))"));
  Run.register "send: incompatible argument bindings at a call in statement position" (fun () ->
      let src =
        "(fn add2 ((x : int) (y : int)) : int (+ x y))\n\
         (fn pick ((pool : Par.pool) (x : (sendable a)) (y : (sendable a))) : unit\n\
        \  (let ((p (Par.spawn pool (lambda ((u : unit)) y)))) ()))\n\
         (fn main ((pool : Par.pool)) : int\n\
        \  (let ((r (ref 0))\n\
        \        (z (pick pool add2 (lambda (x) (lambda (y) (+ x (+ y (deref r))))))))\n\
        \    0))"
      in
      typed src;
      match List.filter (fun (d : Diag.t) -> d.code = "send/mode-mismatch") (send_diags src) with
      | [ d ] -> Run.eq ~show:Fun.id d.message "the arguments instantiate `a` with incompatible modes"
      | ds -> failwith (Printf.sprintf "expected one send/mode-mismatch, got %d: %s" (List.length ds) (show_codes (codes src))));
  Run.register "send: a let-alias of a demand-carrying primitive keeps its scheme" (fun () ->
      ignore (only ~wf:1 "send/not-sendable-type" "(fn f ((u : unit)) : (atomic (ref int))\n  (let ((mk Atomic.make)) (mk (ref 0))))");
      ignore
        (only "send/not-sendable-type"
           "(fn f ((pool : Par.pool)) : int\n\
           \  (let ((mk Atomic.make) (cell (mk (ref 0))))\n\
           \    (parallel pool (a (do (set! (Atomic.get cell) 5) 1)) (b (deref (Atomic.get cell))) (+ a b))))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((k : (domain_local (ref int)))) : unit (let ((st Par.Dls.set)) (st k (ref 0))))");
      ignore (only ~wf:1 "send/not-sendable-type" "(fn f ((at : (atomic (ref int)))) : unit (let ((st Atomic.set)) (st at (ref 1))))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((at : (atomic (ref int)))) : (ref int) (let ((ex Atomic.exchange)) (ex at (ref 1))))");
      (* positive controls *)
      accepted "(fn f ((u : unit)) : (atomic int) (let ((mk Atomic.make)) (mk 0)))";
      accepted "(fn f ((u : unit)) : (tuple (atomic int) (atomic string))\n  (let ((mk Atomic.make)) (tuple (mk 1) (mk \"s\"))))";
      accepted "(fn f ((at : (atomic int))) : unit (let ((st Atomic.set)) (st at 1)))");
  Run.register "send: a partial-application alias keeps its demands" (fun () ->
      has "send/unsendable-capture"
        "(fn f ((pool : Par.pool)) : (Par.promise unit)\n\
        \  (let ((r (ref 0)) (sp (Par.spawn pool))) (sp (lambda ((u : unit)) (set! r 1)))))";
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((pool : Par.pool)) : (Par.promise (ref int))\n\
           \  (let ((sp (Par.spawn pool))) (sp (lambda ((u : unit)) (ref 0)))))");
      accepted "(fn f ((pool : Par.pool)) : (Par.promise int)\n  (let ((sp (Par.spawn pool))) (sp (lambda ((u : unit)) 1))))");
  Run.register "send: a parameter of a demand-carrying arrow type is checked at its applications" (fun () ->
      ignore
        (only "send/unsendable-capture"
           "(fn f ((g : (-> (sendable (-> unit unit)) unit)) (r : (ref int))) : unit (g (lambda ((u : unit)) (set! r 1))))");
      accepted "(fn f ((g : (-> (sendable (-> unit unit)) unit)) (r : int)) : unit (g (lambda ((u : unit)) (if (= r 0) () ()))))");
  Run.register "send: no (sendable ..) parameter fix for an intrinsically local type" (fun () ->
      let d = only ~wf:1 "send/not-sendable-type" "(fn f ((x : (ref int))) : (atomic (ref int)) (Atomic.make x))" in
      Run.eq ~show:string_of_int (List.length d.fixes) 0)

(* alias chains keep the scheme; a let-bound value's generalised variables are rigid
   in its body. *)
let init_alias_chains () =
  Run.register "send: an alias of an alias keeps the demand" (fun () ->
      ignore (only ~wf:1 "send/not-sendable-type" "(fn f ((u : unit)) : (atomic (ref int))\n  (let ((mk Atomic.make) (mk2 mk)) (mk2 (ref 0))))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((pool : Par.pool)) : (Par.promise (ref int))\n\
           \  (let ((sp Par.spawn) (sp2 sp)) (sp2 pool (lambda ((u : unit)) (ref 0)))))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((k : (domain_local (ref int)))) : unit (let ((st Par.Dls.set) (st2 st)) (st2 k (ref 0))))");
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((u : unit)) : (atomic (ref int))\n  (let ((mk Atomic.make) (mk2 mk) (mk3 mk2)) (mk3 (ref 0))))");
      accepted "(fn f ((u : unit)) : (atomic int)\n  (let ((mk Atomic.make) (mk2 mk)) (mk2 0)))");
  Run.register "send: a let-bound value's generalised variables are rigid in its body" (fun () ->
      let d = only ~wf:1 "send/not-sendable-type" "(fn f ((u : unit)) : (atomic (ref int))\n  (let ((mk (lambda (x) (Atomic.make x)))) (mk (ref 0))))" in
      Run.contains d.message "G-Var";
      let d =
        only ~wf:1 "send/not-sendable-type"
          "(fn f ((u : unit)) : (atomic (ref int))\n  (let ((mk (lambda ((x : (ref int))) (Atomic.make x)))) (mk (ref 0))))"
      in
      Run.contains d.message "G-Local";
      (* letrec members likewise *)
      ignore
        (only ~wf:1 "send/not-sendable-type"
           "(fn f ((u : unit)) : (atomic (ref int))\n  (letrec ((mk (x) (Atomic.make x))) (mk (ref 0))))");
      (* positive controls *)
      accepted "(fn f ((u : unit)) : int (let ((id (lambda (x) x))) (id 1)))";
      accepted "(fn f ((u : unit)) : (atomic int) (let ((mk (lambda ((x : int)) (Atomic.make x)))) (mk 1)))";
      accepted "(fn f ((u : unit)) : int (let ((k (lambda (x) (lambda (y) x)))) ((k 1) 2)))")

(* The moded flow check at every 06 §7.4 flow point, send/mode-mismatch, written-type
   well-formedness and the sendable-result rule. *)

let local_fn =
  "(val cache : (Hashtbl.t string int) (Hashtbl.create 16))\n(fn h ((u : unit)) : int (Hashtbl.length cache))\n"

let init_flow () =
  Run.register "send: (List.map (Par.spawn pool) thunks) is send/mode-mismatch" (fun () ->
      ignore
        (only "send/mode-mismatch"
           "(fn f ((pool : Par.pool) (thunks : (list (-> unit unit)))) : (list (Par.promise unit))\n\
           \  (List.map (Par.spawn pool) thunks))"));
  Run.register "send: (run (Par.spawn pool)) against a plain parameter" (fun () ->
      let d =
        only "send/mode-mismatch"
          "(fn run ((f : (-> (-> unit unit) (Par.promise unit)))) : unit ())\n\
           (fn g ((pool : Par.pool)) : unit (run (Par.spawn pool)))"
      in
      Run.eq ~show:Fun.id d.message "`(Par.spawn pool)` requires a sendable argument; this position would lose that requirement";
      if String.length d.message > 160 then failwith "headline over 160 bytes";
      Run.eq ~show:(Option.value ~default:"-") d.expected (Some "(-> (-> unit unit) (Par.promise unit))");
      Run.eq (titles d) [ "annotate the parameter `(sendable (-> ..))` or apply it directly" ];
      Run.eq d.primary.path [ 1; 5; 1 ]);
  Run.register "send: (id (Par.spawn pool)) is send/mode-mismatch" (fun () ->
      ignore
        (only "send/mode-mismatch"
           "(fn id ((x : a)) : a x)\n\
            (fn g ((pool : Par.pool)) : unit (let ((h (id (Par.spawn pool)))) ()))"));
  Run.register "send: a (sendable (-> ..)) parameter keeps the demand" (fun () ->
      accepted
        "(fn run ((f : (-> (sendable (-> unit unit)) (Par.promise unit)))) : unit ())\n\
         (fn g ((pool : Par.pool)) : unit (run (Par.spawn pool)))");
  Run.register "send: a sendable field" (fun () ->
      let job = "(type job (record (run : (sendable (-> unit int)))))\n" in
      let d = only "send/unsendable-capture" (job ^ "(fn mk ((r : (ref int))) : job {run (lambda ((u : unit)) (deref r))})") in
      Run.contains d.message "r : (ref int)";
      ignore (only "send/local-arrow" (job ^ local_fn ^ "(fn mk ((u : unit)) : job {run h})"));
      let job2 = "(type job2 (record (mutable run : (sendable (-> unit int)))))\n" in
      ignore
        (only "send/unsendable-capture"
           (job2 ^ "(fn upd ((j : job2) (r : (ref int))) : unit (set! (. j run) (lambda ((u : unit)) (deref r))))"));
      ignore (only "send/local-arrow" (job2 ^ local_fn ^ "(fn upd ((j : job2)) : unit (set! (. j run) h))"));
      ignore (only "send/local-arrow" (job ^ local_fn ^ "(fn upd ((j : job)) : job {j with run h})"));
      ignore
        (only "send/unsendable-capture"
           (job ^ "(fn upd ((j : job) (r : (ref int))) : job {j with run (lambda ((u : unit)) (deref r))})"));
      (* positive controls *)
      accepted (job ^ "(fn mk ((r : int)) : job {run (lambda ((u : unit)) r)})");
      accepted (job2 ^ "(fn upd ((j : job2)) : unit (set! (. j run) (lambda ((u : unit)) 1)))"));
  Run.register "send: a (list (sendable (-> unit int))) val with a local element" (fun () ->
      ignore (only "send/local-arrow" (local_fn ^ "(val jobs : (list (sendable (-> unit int))) [h])"));
      accepted "(fn k ((u : unit)) : int 1)\n(val jobs : (list (sendable (-> unit int))) [k])");
  Run.register "send: written types" (fun () ->
      let src = "(fn f ((x : (atomic (ref int)))) : unit ())" in
      let d = only "send/not-sendable-type" src in
      Run.eq d.primary.path [ 0; 2; 0; 2 ];
      Run.eq (d.primary.span.start.off, d.primary.span.stop.off) (12, 30);
      if not (ill_formed d) then failwith ("not a well-formedness message: " ^ d.message);
      ignore (only "send/not-sendable-type" "(fn f ((x : (domain_local (ref int)))) : unit ())");
      ignore (only "send/not-sendable-type" "(fn f ((x : (Par.promise (ref int)))) : unit ())");
      ignore (only "send/not-sendable-type" "(fn f ((u : unit)) : (list (atomic (ref int))) [])");
      ignore (only "send/not-sendable-type" "(type t (record (c : (atomic (ref int)))))");
      ignore (only "send/not-sendable-type" "(type t (| (A (atomic (ref int))) B))");
      accepted "(fn f ((x : (atomic a))) : unit ())";
      accepted "(fn f ((x : (atomic (list a)))) : unit ())";
      accepted "(fn f ((x : (atomic int)) (y : (Par.promise (list a))) (z : (sendable (-> unit int)))) : unit ())";
      let d = only "send/not-sendable-type" "(fn f ((u : unit)) : unit (let ((r (: (ref 0) (sendable (ref int))))) ()))" in
      Run.eq d.primary.path [ 0; 5; 1; 0; 1; 2 ];
      accepted "(fn f ((u : unit)) : unit (let ((r (: 0 (sendable int)))) ()))");
  Run.register "send: (: e (sendable T)) checks e, then e is assumed" (fun () ->
      (* the annotation reports the capture; the later use of g is not reported again *)
      ignore
        (only "send/unsendable-capture"
           "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
           \  (let ((g (: (lambda ((u : unit)) (deref r)) (sendable (-> unit int))))) (Par.spawn pool g)))");
      accepted
        "(fn f ((pool : Par.pool) (r : int)) : (Par.promise int)\n\
        \  (let ((g (: (lambda ((u : unit)) r) (sendable (-> unit int))))) (Par.spawn pool g)))";
      (* a plain annotation that would lose a demand *)
      ignore
        (only "send/mode-mismatch"
           "(fn g ((pool : Par.pool)) : unit (let ((h (: (Par.spawn pool) (-> (-> unit unit) (Par.promise unit))))) ()))"));
  Run.register "send: a fn with a sendable arrow result" (fun () ->
      ignore (only "send/unsendable-capture" "(fn mk ((r : (ref int))) : (sendable (-> unit int)) (lambda ((u : unit)) (deref r)))");
      ignore (only "send/local-arrow" (local_fn ^ "(fn mk ((u : unit)) : (sendable (-> unit int)) h)"));
      accepted "(fn mk ((r : int)) : (sendable (-> unit int)) (lambda ((u : unit)) r))";
      (* a fn result that would lose a demand *)
      ignore
        (only "send/mode-mismatch" "(fn g ((pool : Par.pool)) : (-> (-> unit unit) (Par.promise unit)) (Par.spawn pool))"));
  Run.register "send: closures smuggled in a list" (fun () ->
      let src =
        "(fn f ((pool : Par.pool) (r : (ref int))) : (list int)\n\
        \  (Par.map pool (lambda (th) (th ())) [ (lambda ((u : unit)) (deref r)) ]))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) [ "send/not-sendable-type" ]);
  Run.register "send: component flow points (tuple, option, list, ref, constructor, branch)" (fun () ->
      let sp = "(fn g ((pool : Par.pool)) : unit (let ((h " and close = ")) ()))" in
      List.iter
        (fun e -> ignore (only "send/mode-mismatch" (sp ^ e ^ close)))
        [ "(tuple (Par.spawn pool) 1)"; "(Some (Par.spawn pool))"; "[ (Par.spawn pool) ]"; "(ref (Par.spawn pool))" ];
      ignore
        (only "send/mode-mismatch"
           "(type box (| (Box (-> (-> unit unit) (Par.promise unit)))))\n\
            (fn g ((pool : Par.pool)) : unit (let ((h (Box (Par.spawn pool)))) ()))");
      accepted
        "(type box (| (Box (-> (sendable (-> unit unit)) (Par.promise unit)))))\n\
         (fn g ((pool : Par.pool)) : unit (let ((h (Box (Par.spawn pool)))) ()))";
      ignore
        (only "send/mode-mismatch"
           "(fn g ((pool : Par.pool)) : int (parallel pool (a (Par.spawn pool)) (b 1) b))"));
  Run.register "send: a demand-carrying value at a let-generalised position" (fun () ->
      (* also rejected by well-formedness: the written result (atomic (ref int)) is ill-formed *)
      (* and the use of the binder is graded too: one diagnostic per rule *)
      let src = "(fn f ((u : unit)) : (atomic (ref int))\n  (let (((tuple mk _) (tuple Atomic.make 0))) (mk (ref 0))))" in
      typed src;
      Run.eq ~show:show_codes (codes src) [ "send/not-sendable-type"; "send/mode-mismatch"; "send/not-sendable-type" ];
      let src =
        "(type (maker a) (record (mk : (-> a (atomic a)))))\n\
         (fn f ((u : unit)) : (atomic (ref int))\n  (let ((r {mk Atomic.make})) ((. r mk) (ref 0))))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) [ "send/not-sendable-type"; "send/mode-mismatch"; "send/not-sendable-type" ];
      (* the field keeps the demand when its written type does *)
      accepted
        "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n\
         (fn f ((u : unit)) : (atomic int)\n  (let ((r {mk Atomic.make})) ((. r mk) 0)))";
      (* .. and a local instance is checked where the holder is used *)
      ignore
        (only "send/not-sendable-type"
           "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n\
            (fn f ((u : unit)) : unit\n  (let ((r {mk Atomic.make})) (let ((c ((. r mk) (ref 0)))) ())))"));
  Run.register "send: (sendable cb) with an n-ary arrow alias keeps its arity" (fun () ->
      accepted
        "(type cb (-> int int int))\n\
         (fn ap ((g : (sendable (-> int int int)))) : int (g 1 2))\n\
         (fn run ((f : (sendable cb))) : int (ap f))");
  Run.register "send: let_gen by node: both macro copies of a generalising let are rigid" (fun () ->
      let src =
        "(defmacro dup :usage \"(dup e)\" ((_ e) (tuple e e)))\n\
         (fn f ((u : unit)) : unit\n\
        \  (let ((p (dup (let ((mk (lambda (x) (Atomic.make x)))) (mk (ref 0)))))) ()))"
      in
      typed src;
      Run.eq ~show:show_codes (codes src) [ "send/not-sendable-type"; "send/not-sendable-type" ])

(* [Tast.file.let_gen] is keyed by node identity. Two copies of one generalising let at the
   same span and path (as copies an expansion makes may be) each keep their own variables: the second
   copy's nodes are relabelled with the first's span and path, so a (span, path) key would let one
   copy's entry stand for the other's and leave it unchecked. *)
let init_let_gen_identity () =
  Run.register "send: let_gen by node identity: copies sharing a span and path are both rigid" (fun () ->
      let src =
        "(fn f ((u : unit)) : unit\n\
        \  (let ((p (tuple (let ((mk (lambda (x) (Atomic.make x)))) (mk (ref 0))) (let ((mk (lambda (x) (Atomic.make x)))) (mk (ref 0)))))) ()))"
      in
      let a = Driver.analyse ~send:false ~file:"test.nl" src in
      let f = match a.tast with Some f -> f | None -> failwith "not typed" in
      let gen = ref f.let_gen in
      (* [b] with [a]'s spans and paths, node by node; let_gen follows the rebuilt nodes *)
      let rec relabel (a : Tast.expr) (b : Tast.expr) : Tast.expr =
        let d : Tast.expr_desc =
          match (a.e, b.e) with
          | Let ([ (_, xa) ], ba), Let ([ (p, xb) ], bb) -> Let ([ (p, relabel xa xb) ], relabel ba bb)
          | Lambda (_, ba), Lambda (ps, bb) -> Lambda (ps, relabel ba bb)
          | App (fa, xas), App (fb, xbs) -> App (relabel fa fb, List.map2 relabel xas xbs)
          | Ref xa, Ref xb -> Ref (relabel xa xb)
          | (Var _ | Lit _), d -> d
          | _ -> failwith "relabel: unexpected shape"
        in
        let b' = { b with e = d; loc = a.loc; path = a.path } in
        gen := List.map (fun ((x : Tast.expr), ids) -> if x == b then (b', ids) else (x, ids)) !gen;
        b'
      in
      let rec swap (e : Tast.expr) : Tast.expr =
        match e.e with
        | Tuple [ c1; c2 ] -> { e with e = Tuple [ c1; relabel c1 c2 ] }
        | Let (bs, b) -> { e with e = Let (List.map (fun (p, x) -> (p, swap x)) bs, swap b) }
        | _ -> e
      in
      let tops = List.map (function Tast.TFn [ fn ] -> Tast.TFn [ { fn with body = swap fn.body } ] | t -> t) f.tops in
      let f' = { f with tops; let_gen = !gen } in
      (match List.map (fun ((x : Tast.expr), _) -> (x.loc, x.path)) f'.let_gen with
      | [ k1; k2 ] when k1 = k2 -> ()
      | _ -> failwith "the copies do not share a key");
      let ds = Send.check_file f' in
      Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/not-sendable-type"; "send/not-sendable-type" ])

(* a cell's contents are invariant: a write meets what the cell holds. *)
let init_cells () =
  Run.register "send: a write into a cell of sendable functions is a flow into its contents" (fun () ->
      let d =
        only "send/unsendable-capture"
          "(fn f ((cells : (array (sendable (-> unit int)))) (r : (ref int))) : bool\n\
          \  (Array.set? cells 0 (lambda ((u : unit)) (deref r))))"
      in
      Run.contains d.message "the closure passed to Array.set? captures r";
      accepted
        "(fn f ((cells : (array (sendable (-> unit int)))) (r : int)) : bool\n\
        \  (Array.set? cells 0 (lambda ((u : unit)) r)))";
      ignore
        (only "send/unsendable-capture"
           "(fn f ((c : (ref (sendable (-> unit int)))) (r : (ref int))) : unit (set! c (lambda ((u : unit)) (deref r))))");
      (* a plain cell admits local functions *)
      accepted "(fn f ((c : (ref (-> unit int))) (r : (ref int))) : unit (set! c (lambda ((u : unit)) (deref r))))";
      (* the reverse: a cell built holding a sendable function flows where its type admits local ones *)
      let d = only "send/local-arrow" "(fn mk ((u : unit)) : (ref (-> int int)) (let ((c (ref (lambda (x) x)))) c))" in
      Run.contains d.message "admits local ones")

(* flagged holders, demand messages, aliases and pattern binders; [read_fixture] reads a fixture under send/ *)
let read_fixture n = Run.read ("nl/tests/unit/send/" ^ n ^ ".nl")

let init_holders_patterns () =
  Run.register "send: a flagged holder is checked where it is applied" (fun () ->
      List.iter
        (fun (n, src) ->
          try ignore (only "send/not-sendable-type" src) with Failure m -> failwith (n ^ ": " ^ m))
        [ ("record field maker",
           "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n            (fn f ((u : unit)) : unit\n  (let ((r {mk Atomic.make})) (let ((a ((. r mk) (ref 0)))) ())))");
          ("record field maker, a bound cell",
           "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n            (fn f ((u : unit)) : unit\n  (let ((r {mk Atomic.make}) (z (ref 0))) (let ((a ((. r mk) z))) ())))");
          ("annotated tuple maker",
           "(fn f ((u : unit)) : unit\n           \  (let (((tuple mk _) (: (tuple Atomic.make 0) (tuple (-> (sendable a) (atomic a)) int)))) (let ((x (mk (ref 0)))) ())))");
          ("maker parameter",
           "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n            (fn f ((r : (maker (ref int)))) : unit\n  (let ((a ((. r mk) (ref 0)))) ()))") ];
      accepted
        "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n         (fn f ((r : (maker int))) : unit\n  (let ((a ((. r mk) 0))) ()))");
  Run.register "send: a lost type-variable demand says so" (fun () ->
      let d =
        only "send/mode-mismatch" "(fn f ((u : unit)) : (atomic int)\n  (let (((tuple mk _) (tuple Atomic.make 0))) (mk 0)))"
      in
      Run.eq ~show:Fun.id d.message "`Atomic.make` requires a sendable type argument; this position would lose that requirement";
      Run.contains (String.concat "; " (titles d)) "(sendable a)");
  Run.register "send: a long value text is cut, never the sentence" (fun () ->
      let d =
        only "send/mode-mismatch"
          "(fn run ((f : (-> (-> unit unit) (Par.promise unit)))) : unit ())\n           (fn a-very-long-function-name-for-a-pool-producing-helper-that-goes-on ((u : unit)) : Par.pool (todo \"p\"))\n           (fn g ((u : unit)) : unit (run (Par.spawn (a-very-long-function-name-for-a-pool-producing-helper-that-goes-on (a-very-long-function-name-for-a-pool-producing-helper-that-goes-on-x ())))))\n           (fn a-very-long-function-name-for-a-pool-producing-helper-that-goes-on-x ((u : unit)) : unit ())"
      in
      if String.length d.message > 160 then failwith "over 160";
      Run.contains d.message "this position would lose that requirement");
  Run.register "send: an alias resolves innermost-outward" (fun () ->
      accepted (read_fixture "alias_scope");
      accepted (read_fixture "alias_scope_nohdr");
      ignore (only "send/unsendable-capture" (read_fixture "alias_hole")));
  Run.register "send: pattern binders take the scrutinee's component Mty" (fun () ->
      List.iter (fun n -> try accepted (read_fixture n) with Failure m -> failwith (n ^ ": " ^ m)) [ "list_cons_match"; "list_singleton_match"; "option_match"; "tuple_match" ];
      ignore
        (only "send/local-arrow"
           "(fn go ((pool : Par.pool) (js : (list (-> unit int)))) : int\n           \  (match js ((:: j _) (Par.join pool (Par.spawn pool j))) ([] 0)))"))

(* a pattern binder over a concrete instance keeps the payload's flag, so its
   application is graded (as a field access is). *)
let init_receiver_patterns () =
  Run.register "send: pattern binders over a concrete receiver are graded" (fun () ->
      List.iter
        (fun n -> try ignore (only "send/not-sendable-type" (read_fixture n)) with Failure m -> failwith (n ^ ": " ^ m))
        [ "let_recpat_param"; "record_pat_param"; "ctor_param" ];
      (* a field callee is named by its source text *)
      let d =
        only "send/not-sendable-type"
          "(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))\n\
           (fn f ((r : (maker (ref int)))) : unit\n  (let ((a ((. r mk) (ref 0)))) ()))"
      in
      Run.contains d.message "`(. r mk)` requires `a` sendable";
      List.iter (fun n -> try accepted (read_fixture n) with Failure m -> failwith (n ^ ": " ^ m)) [ "record_pat_ok"; "ctor_payload_ok" ])

(* module boundaries (site 6, send/sig-grade), forbidden imports, par-in-fiber. *)
let all_send_codes src = List.map Diag.code (send_diags src)

(* exactly [send/forbidden-import]; the import or require may leave the file untyped *)
let forbidden src =
  Run.eq ~show:show_codes (all_send_codes src) [ "send/forbidden-import" ];
  let d = List.hd (send_diags src) in
  d

let init_boundaries () =
  Run.register "send: a sig type declared sendable over a mutable record" (fun () ->
      let d = only "send/sig-grade" "(module M (sig (type t sendable)) (type t (record (mutable n : int))))" in
      Run.contains d.message "field `n`";
      ignore (only "send/sig-grade" "(module M (sig (type t sendable)) (type t (ref int)))");
      accepted "(module M (sig (type t sendable)) (type t (record (n : int))))";
      accepted "(module M (sig (type t)) (type t (record (mutable n : int))))");
  Run.register "send: (type (box a) sendable)" (fun () ->
      accepted "(module M (sig (type (box a) sendable)) (type (box a) (| (Box a))))";
      let d = only "send/sig-grade" "(module M (sig (type (box a) sendable)) (type (box a) (| (Box a (ref int)))))" in
      Run.contains d.message "constructor `Box`");
  Run.register "send: a sig val declared sendable over a local body" (fun () ->
      let d =
        only "send/sig-grade"
          "(module M (sig (val f : (sendable (-> int int))))\n\
          \  (val cache : (Hashtbl.t string int) (Hashtbl.create 1))\n\
          \  (fn f ((x : int)) : int (+ x (Hashtbl.length cache))))"
      in
      Run.contains d.message "cache";
      (* a plain sig arrow is local: anything conforms *)
      accepted
        "(module M (sig (val f : (-> int int)))\n\
        \  (val cache : (Hashtbl.t string int) (Hashtbl.create 1))\n\
        \  (fn f ((x : int)) : int (+ x (Hashtbl.length cache))))";
      accepted "(module M (sig (val f : (sendable (-> int int)))) (fn f ((x : int)) : int (+ x 1)))";
      (* (sendable a) on the implementation but not the declaration *)
      let d = only "send/sig-grade" "(module M (sig (val f : (-> a (atomic a)))) (fn f ((x : (sendable a))) : (atomic a) (Atomic.make x)))" in
      Run.contains d.message "`a`");
  Run.register "send: a file sig" (fun () ->
      let d =
        only "send/sig-grade"
          "(sig Main (val f : (sendable (-> int int))))\n\
           (val cache : (Hashtbl.t string int) (Hashtbl.create 1))\n\
           (fn f ((x : int)) : int (+ x (Hashtbl.length cache)))"
      in
      Run.contains d.message "cache";
      let d = only "send/sig-grade" "(sig Main (type t sendable))\n(type t (record (mutable n : int)))" in
      Run.contains d.message "field `n`");
  Run.register "send: a functor argument whose type is local where the parameter sig says sendable" (fun () ->
      let src = "(module A (type t (ref int)))\n(sig S (type t sendable))\n(functor F ((X : S)) (val z : int 0))\n(module B (F A))" in
      let d = only "send/sig-grade" src in
      Run.eq ~show:(fun p -> String.concat "," (List.map string_of_int p)) d.primary.path [ 3 ];
      accepted "(module A (type t int))\n(sig S (type t sendable))\n(functor F ((X : S)) (val z : int 0))\n(module B (F A))";
      (* a sealed argument: abstract without sendable *)
      ignore
        (only "send/sig-grade"
           "(module A (sig (type t)) (type t int))\n(sig S (type t sendable))\n(functor F ((X : S)) (val z : int 0))\n(module B (F A))");
      (* a parameter sig val declared sendable over a local argument *)
      let d =
        only "send/sig-grade"
          "(module A (val cache : (Hashtbl.t string int) (Hashtbl.create 1)) (fn f ((x : int)) : int (+ x (Hashtbl.length cache))))\n\
           (sig S (val f : (sendable (-> int int))))\n\
           (functor F ((X : S)) (val z : int 0))\n\
           (module B (F A))"
      in
      Run.contains d.message "cache");
  Run.register "send: forbidden imports" (fun () ->
      List.iter
        (fun src ->
          let d = forbidden src in
          Run.contains d.message "is not importable; use Par (07 §6)")
        [ "(import Domain)"; "(import Domainslib (ocaml \"x.nli\"))"; "(import Thread)"; "(require domainslib)"; "(require threads.posix)";
          "(require threads)" ];
      Run.eq ~show:Fun.id (forbidden "(import Domain)").message "Domain is not importable; use Par (07 §6)";
      let nli = Testlib.temp_file "forbidden" ".nli" in
      Out_channel.with_open_bin nli (fun oc -> output_string oc "(val spawn : (-> (-> unit unit) unit) (shim \"Domain.spawn\"))\n");
      let d = forbidden (Printf.sprintf "(import Spawner (ocaml %S))\n(fn f ((u : unit)) : unit ())" nli) in
      Run.eq ~show:Fun.id d.primary.span.file nli;
      Sys.remove nli);
  Run.register "send: par-in-fiber" (fun () ->
      let d =
        only "send/par-in-fiber"
          "(fn f ((pool : Par.pool) (p : (Par.promise unit))) : unit\n\
          \  (Eio.Fiber.both (lambda ((u : unit)) (Par.join pool p)) (lambda ((u : unit)) ())))"
      in
      if d.severity <> Diag.Warning then failwith "not a warning";
      accepted
        "(fn work ((pool : Par.pool) (p : (Par.promise unit))) : unit (Par.join pool p))\n\
         (fn f ((pool : Par.pool) (p : (Par.promise unit))) : unit\n\
        \  (Eio.Fiber.both (lambda ((u : unit)) (work pool p)) (lambda ((u : unit)) ())))";
      ignore
        (only "send/par-in-fiber"
           "(fn f ((pool : Par.pool)) : unit\n\
           \  (Eio.Fiber.all [(lambda ((u : unit)) (parallel pool (a 1) (b 2) (if (= (+ a b) 3) () ())))]))");
      (* Fiber.map's and Clock.with-timeout?'s lambdas are fibers too *)
      let d =
        only "send/par-in-fiber"
          "(fn f ((pool : Par.pool) (p : (Par.promise unit))) : (list unit)\n\
          \  (Eio.Fiber.map (lambda ((x : int)) (Par.join pool p)) [1 2]))"
      in
      Run.contains d.message "Eio.Fiber.map";
      if d.severity <> Diag.Warning then failwith "map: not a warning";
      let d =
        only "send/par-in-fiber"
          "(fn f ((c : Eio.clock) (pool : Par.pool) (p : (Par.promise unit))) : (option unit)\n\
          \  (Eio.Clock.with-timeout? c (Duration.of-ms 5) (lambda ((u : unit)) (Par.join pool p))))"
      in
      Run.contains d.message "Eio.Clock.with-timeout?";
      if d.severity <> Diag.Warning then failwith "with-timeout?: not a warning";
      accepted
        "(fn work ((pool : Par.pool) (p : (Par.promise unit))) : unit (Par.join pool p))\n\
         (fn f ((pool : Par.pool) (p : (Par.promise unit))) : (list unit)\n\
        \  (Eio.Fiber.map ~max_fibers:1 (lambda ((x : int)) (work pool p)) [1]))")

(* a functor body trusts its parameter's declarations, so every argument is
   checked at the application, an applied functor included (declared against declared). *)
let init_functor_bodies () =
  let app_a = "(module A (val cache : (Hashtbl.t string int) (Hashtbl.create 1)) (fn g ((x : int)) : int (+ x (Hashtbl.length cache))))\n" in
  let f_plain = "(functor F ((X : (sig (val g : (-> int int))))) (fn g ((x : int)) : int (X.g x)))\n(module N (F A))\n" in
  let path (d : Diag.t) = String.concat "," (List.map string_of_int d.primary.path) in
  Run.register "send: a functor body sees its parameter's declared vals and types" (fun () ->
      (* a sendable sig arrow, applied through Par.map in the functor body *)
      accepted
        "(functor G ((Y : (sig (val g : (sendable (-> int int))))))\n\
        \  (fn h ((pool : Par.pool)) : (list int) (Par.map pool Y.g [1])))";
      (* with the val declared sendable, Y.t is sendable by declaration in the body *)
      accepted
        "(module B (type t int) (fn mk ((u : unit)) : t 0))\n\
         (functor G ((Y : (sig (type t sendable) (val mk : (sendable (-> unit t))))))\n\
        \  (fn h ((pool : Par.pool)) : unit (parallel pool (a (Y.mk ())) (b 2) ())))\n\
         (module P (G B))";
      (* with a plain sig arrow the val is local (07 §5, Close tradeoff 5), and B.t is (ref int) *)
      Run.eq ~show:show_codes
        (codes
           "(module B (type t (ref int)) (fn mk ((u : unit)) : t (ref 0)))\n\
            (functor G ((Y : (sig (type t sendable) (val mk : (-> unit t)))))\n\
           \  (fn h ((pool : Par.pool)) : unit (parallel pool (a (Y.mk ())) (b 2) ())))\n\
            (module P (G B))")
        [ "send/unsendable-capture"; "send/sig-grade" ];
      (* no body diagnostic; the application is rejected, since N.g (F.g) mentions F.X.g,
         declared with a plain arrow *)
      List.iter
        (fun (n, body, at) ->
          let d = only "send/sig-grade" (app_a ^ f_plain ^ "(functor G ((Y : (sig (val g : (sendable (-> int int))))))\n" ^ body ^ ")\n(module P (G N))") in
          Run.contains d.message "F.X.g";
          if path d <> at then failwith (n ^ ": at " ^ path d))
        [ ("parallel-branches", "  (fn h ((pool : Par.pool)) : int (parallel pool (a (Y.g 1)) (b (Y.g 2)) (+ a b)))", "4");
          ("sendable-param", "  (fn run ((f : (sendable (-> int int)))) : int (f 1))\n  (fn h ((u : unit)) : int (run Y.g))", "4") ];
      (* a direct local argument, only the application *)
      ignore
        (only "send/sig-grade"
           (app_a
          ^ "(functor G ((Y : (sig (val g : (sendable (-> int int))))))\n\
            \  (fn h ((pool : Par.pool)) : int (parallel pool (a (Y.g 1)) (b (Y.g 2)) (+ a b))))\n\
             (module P (G A))")));
  Run.register "send: an applied-functor argument's vals are checked" (fun () ->
      let g = "(functor G ((Y : (sig (val g : (sendable (-> int int)))))) (val z : int 0))\n(module P (G N))" in
      (* F's body implementation, local through F.X.g *)
      let d =
        only "send/sig-grade"
          ("(module A (sig (val g : (-> int int))) (fn g ((x : int)) : int (+ x 1)))\n" ^ f_plain ^ g)
      in
      if path d <> "4" then failwith ("body implementation at " ^ path d);
      (* F's body mentions its own local val *)
      let d =
        only "send/sig-grade"
          (app_a
         ^ "(functor F ((X : (sig (val g : (-> int int))))) (val c2 : (Hashtbl.t string int) (Hashtbl.create 1)) (fn g ((x : int)) : int (+ (Hashtbl.length c2) x)))\n\
            (module N (F A))\n" ^ g)
      in
      Run.contains d.message "c2";
      if path d <> "4" then failwith ("local val at " ^ path d);
      (* F's result signature declares g sendable: declared against declared *)
      accepted
        ("(module A (fn g ((x : int)) : int (+ x 1)))\n\
          (functor F ((X : (sig (val g : (sendable (-> int int)))))) (sig (val g : (sendable (-> int int)))) (fn g ((x : int)) : int (X.g x)))\n\
          (module N (F A))\n" ^ g);
      (* a plain arrow in F's result signature is local *)
      let d =
        only "send/sig-grade"
          ("(module A (fn g ((x : int)) : int (+ x 1)))\n\
            (functor F ((X : (sig (val g : (sendable (-> int int)))))) (sig (val g : (-> int int))) (fn g ((x : int)) : int (X.g x)))\n\
            (module N (F A))\n" ^ g)
      in
      Run.contains d.message "F's result signature declares `g : (-> int int)`, a plain arrow, which is local");
  Run.register "send: a sealed argument is reported by its signature" (fun () ->
      let d =
        only "send/sig-grade"
          "(module A (sig (val g : (-> int int))) (fn g ((x : int)) : int (+ x 1)))\n\
           (functor G ((Y : (sig (val g : (sendable (-> int int)))))) (val z : int 0))\n\
           (module P (G A))"
      in
      Run.eq ~show:Fun.id d.message
        "G's parameter Y declares `g : (sendable (-> int int))`, but A's signature declares `g : (-> int int)`, a plain arrow, which is local";
      match d.secondary with
      | [ (s, label) ] -> if s.span.start.line <> 1 || label <> "declared here" then failwith "secondary not at A's sig item"
      | _ -> failwith "expected one secondary");
  Run.register "send: a sig type over a functor parameter's abstract type names it" (fun () ->
      let d =
        only "send/sig-grade"
          "(module A (type t int))\n(functor F ((X : (sig (type t)))) (sig (type u sendable)) (type u X.t))\n(module N (F A))"
      in
      Run.contains d.message "X.t";
      if path d = "1" then failwith "at the functor form");
  Run.register "send: Eio.Domain_manager is a path component" (fun () ->
      List.iter
        (fun (p, b) -> if Nli.forbidden_ocaml_path p <> b then failwith p)
        [ ("Eio.Domain_manager", true); ("Eio.Domain_manager.run", true); ("Eio.Domain_managerX.run", false);
          ("Eio.Executor_pool.submit", true); ("Domain.spawn", true); ("Domainx.spawn", false) ]);
  Run.register "send: shim paths are canonicalised; Nl_rt is prelude-only" (fun () ->
      List.iter
        (fun (p, b) -> if Nli.forbidden_ocaml_path p <> b then failwith p)
        [ ("Stdlib__Domain.spawn", true); ("Stdlib.Stdlib__Domain.spawn", true); ("Domainslib__Task.async", true);
          ("Stdlib__Thread.create", true); ("Nl_rt.Par.spawn", true); ("Nl_rt__Par.spawn", true); ("Nl_rt.Guard.create", true);
          ("Nl_rt.abort", true); ("Nl_rt_eio.run", true); ("Eio__Domain_manager.run", true); ("Stdlib__List.map", false);
          ("Nl_rtx.f", false); ("Stdlib.Domainx.f", false) ];
      Run.eq ~show:Fun.id (Nli.canonical_ocaml_path "Stdlib__Domain.spawn") "Domain.spawn";
      Run.eq ~show:Fun.id (Nli.canonical_ocaml_path "Nl_rt__Par.spawn") "Nl_rt.Par.spawn");
  (* a shim is a plain dotted path or a parenthesised operator *)
  Run.register "send: the shim grammar" (fun () ->
      List.iter
        (fun (p, b) -> if Nli.plain_shim p <> b then failwith p)
        [ ("Domain.spawn", true); ("Nl_rt.List.hd_opt", true); ("a", true); ("succ'", true); ("Stdlib.( + )", true);
          ("( +. )", true); ("Stdlib.( <> )", true); ("_x", true); ("Domain .spawn", false); ("(Domain.spawn)", false);
          ("Stdlib.Fun.id Domain.spawn", false); ("Domain.", false); (".spawn", false); ("domain.spawn", false);
          ("Stdlib.(+)", false); ("Stdlib.( +  )", false); ("( a )", false); ("", false); ("Domain.spawn\n", false);
          ("Stdlib.( + ).x", false) ];
      match Nli.parse ~file:"x.nli" "(val spawn : (-> (-> unit a) a) (shim \"Domain .spawn\"))" with
      | Ok _ -> failwith "accepted"
      | Error [ d ] -> Run.eq ~show:Fun.id d.code "parse/bad-form"
      | Error _ -> failwith "more than one error")

(* unsafe_sendable (07 §9), --deny-unsafe, the trust counts and the audit list. *)
let deny_diags src =
  let _, ds = Driver.check_source ~deny_unsafe:true ~file:"test.nl" src in
  List.filter (fun d -> Diag.phase d = "send") ds

(* [src] written as test.nl beside [nlis] (name, text) in a fresh directory; [k] gets its path *)
let with_files nlis src k =
  let dir = Testlib.temp_dir "nl_send" "" in
  let w name text = Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text) in
  List.iter (fun (n, t) -> w n t) nlis;
  w "test.nl" src;
  let path = Filename.concat dir "test.nl" in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun n -> Sys.remove (Filename.concat dir n)) ("test.nl" :: List.map fst nlis);
      Sys.rmdir dir)
    (fun () -> k path)

let zarith_nli =
  "(type t opaque sendable (audit \"Zarith Z.t is immutable; all operations allocate fresh values\"))\n\
   (val of_int : (-> int t) sendable (audit \"pure; no global state\"))\n\
   (val mul : (-> t t t) sendable (audit \"pure; no global state\"))\n"

let init_unsafe () =
  Run.register "send: unsafe_sendable on the occurrence" (fun () ->
      accepted
        "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
        \  (Par.spawn pool (unsafe_sendable (lambda ((u : unit)) (deref r)) \"r is read only here\")))");
  Run.register "send: a direct binder is assumed" (fun () ->
      accepted
        "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
        \  (let ((y (unsafe_sendable r \"x\"))) (Par.spawn pool (lambda ((u : unit)) (deref y)))))");
  Run.register "send: an alias is ordinary" (fun () ->
      let d =
        only "send/unsendable-capture"
          "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
          \  (let ((y (unsafe_sendable r \"x\")) (z y)) (Par.spawn pool (lambda ((u : unit)) (deref z)))))"
      in
      Run.contains d.message "z : (ref int)");
  Run.register "send: the argument waiver" (fun () ->
      accepted "(fn f ((u : unit)) : unit (let ((a (Atomic.make (unsafe_sendable (ref 0) \"x\")))) ()))");
  Run.register "send: operands of unsafe_sendable are not captures" (fun () ->
      accepted
        "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
        \  (Par.spawn pool (lambda ((u : unit)) (unsafe_sendable (deref r) \"x\"))))");
  (* the assumption on a direct binder lives only in m(y) for
     captures; any other use of y is ordinary, and the waiver needs an argument that is directly an
     Unsafe node *)
  Run.register "send: a direct binder is ordinary as an argument (no waiver through y)" (fun () ->
      ignore
        (only "send/not-sendable-type"
           "(fn f ((r : (ref int))) : unit (let ((y (unsafe_sendable r \"x\")) (a (Atomic.make y))) ()))");
      (* nor an alias of it *)
      ignore
        (only "send/not-sendable-type"
           "(fn f ((r : (ref int))) : unit (let ((y (unsafe_sendable r \"x\")) (z y) (a (Atomic.make z))) ()))"));
  Run.register "send: a direct binder's grade is assumed in a partial application, an alias's is not" (fun () ->
      let get = "(fn get ((c : (ref int)) (u : unit)) : int (deref c))\n" in
      accepted
        (get
       ^ "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
         \  (let ((y (unsafe_sendable r \"x\"))) (Par.spawn pool (get y))))");
      ignore
        (only "send/local-arrow"
           (get
          ^ "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
            \  (let ((y (unsafe_sendable r \"x\")) (z y)) (Par.spawn pool (get z))))")));
  Run.register "send: --deny-unsafe" (fun () ->
      let src =
        "(fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
        \  (let ((y (unsafe_sendable r \"x\"))) (Par.spawn pool (lambda ((u : unit)) (unsafe_sendable (deref y) \"z\")))))"
      in
      typed src;
      let ds = deny_diags src in
      Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/unsafe-denied"; "send/unsafe-denied" ];
      List.iter (fun (d : Diag.t) -> Run.eq ~show:Fun.id d.message "unsafe_sendable is denied by --deny-unsafe") ds;
      Run.eq ~show:(fun l -> String.concat ";" (List.map string_of_int l)) (List.map (fun (d : Diag.t) -> d.primary.span.start.col) ds) [ 12; 75 ];
      (* without the flag the program is accepted *)
      Run.eq ~show:show_codes (codes src) []);
  Run.register "trust: unsafe_sendable and audited counts" (fun () ->
      let src =
        "(import Z (ocaml \"zarith.nli\"))\n\
         (fn f ((pool : Par.pool) (r : (ref int))) : (Par.promise int)\n\
        \  (let ((y (unsafe_sendable r \"x\"))) (Par.spawn pool (lambda ((u : unit)) (unsafe_sendable (deref y) \"z\")))))\n"
      in
      with_files [ ("zarith.nli", zarith_nli) ] src (fun path ->
          let a = Driver.analyse ~file:path src in
          (match List.filter Diag.is_error a.diags with [] -> () | d :: _ -> failwith (d.code ^ ": " ^ d.message));
          Run.eq ~show:string_of_int a.trust.unsafe_sendable 2;
          Run.eq ~show:string_of_int a.trust.audited 3;
          Run.eq ~show:string_of_int a.trust.assumed 0;
          match a.tast with
          | None -> failwith "untyped"
          | Some f ->
              Run.eq (Send.trust f) (2, 3);
              let es = Send.audit_entries f in
              Run.eq ~show:(String.concat "; ")
                (List.map (fun (e : Send.audit_entry) -> (match e.kind with `Unsafe -> "unsafe " | `Audit -> "audit ") ^ e.ty ^ " " ^ e.reason) es)
                [ "unsafe (ref int) x"; "unsafe int z";
                  "audit (type Z.t opaque) Zarith Z.t is immutable; all operations allocate fresh values";
                  "audit (val Z.of_int : (-> int t)) pure; no global state"; "audit (val Z.mul : (-> t t t)) pure; no global state" ]));
  (* a Quota.t is sendable, so domains share one budget *)
  Run.register "send: Quota.t is sendable" (fun () ->
      accepted
        "(fn f ((pool : Par.pool) (q : Quota.t)) : int\n\
        \  (parallel pool (a (Quota.remaining q)) (b (Quota.remaining q)) (+ a b)))";
      accepted
        "(fn f ((pool : Par.pool) (q : Quota.t)) : (Par.promise Quota.spent)\n\
        \  (Par.spawn pool (lambda ((u : unit)) (Quota.spend q 1))))";
      (* a (paid) call inside a sendable callback *)
      let nli =
        "(val chat : (-> (~quota : Quota.t) string (result string string)) (shim \"Paid_stub.chat\") (paid) sendable (audit \"pure string work\"))\n"
      in
      let src =
        "(import S (ocaml \"paid.nli\"))\n\
         (fn f ((pool : Par.pool) (q : Quota.t)) : (Par.promise (result string string))\n\
        \  (Par.spawn pool (lambda ((u : unit)) (S.chat ~quota:q \"x\"))))\n"
      in
      with_files [ ("paid.nli", nli) ] src (fun path ->
          let _, ds = Driver.check_source ~file:path src in
          Run.eq ~show:show_codes (List.map Diag.code (List.filter Diag.is_error ds)) []));
  (* a user .nli item whose written type mentions a checked constructor is
     audit-requiring; a shim into Atomic is forbidden (the prelude Atomic is the interface) *)
  Run.register "send: checked constructors in a user .nli need sendable (audit ..)" (fun () ->
      let run nli src k =
        with_files [ ("cells.nli", nli) ] ("(import C (ocaml \"cells.nli\"))\n" ^ src) (fun path ->
            let a = Driver.analyse ~file:path (In_channel.with_open_bin path In_channel.input_all) in
            k a (List.filter Diag.is_error a.diags))
      in
      let unit_fn = "(fn f ((u : unit)) : unit ())\n" in
      List.iter
        (fun (item, ctor) ->
          run item unit_fn (fun _ ds ->
              Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/missing-audit" ];
              let d = List.hd ds in
              Run.contains d.message (Printf.sprintf "mentions `%s` (a checked constructor)" ctor);
              Run.contains d.message "must carry `sendable (audit";
              if String.length d.message > 160 then failwith "headline over 160 bytes";
              Run.eq ~show:Fun.id (Filename.basename d.primary.span.file) "cells.nli"))
        [ ("(val wrap : (-> a (atomic a)) (shim \"Cells.wrap\"))\n", "atomic");
          ("(val guard : (-> (-> unit a) (mutex a)) (shim \"Cells.guard\"))\n", "mutex");
          ("(val key : (-> a (domain_local a)) (shim \"Cells.key\"))\n", "domain_local");
          ("(val run : (-> (list (Par.promise a)) unit) (shim \"Cells.run\"))\n", "Par.promise");
          ("(type (box a) (record (cell : (atomic a))) (shim \"Cells.box\"))\n", "atomic") ];
      (* the name is in the message *)
      run "(val wrap : (-> a (atomic a)) (shim \"Cells.wrap\"))\n" unit_fn (fun _ ds ->
          Run.contains (List.hd ds).message "`wrap` mentions `atomic`");
      (* audited: accepted and counted *)
      run "(val wrap : (-> a (atomic a)) (shim \"Cells.wrap\") sendable (audit \"test\"))\n" unit_fn (fun a ds ->
          Run.eq ~show:show_codes (List.map Diag.code ds) [];
          Run.eq ~show:string_of_int a.trust.audited 1);
      (* an item not mentioning one is unaffected *)
      run "(val id : (-> a a) (shim \"Cells.id\"))\n" unit_fn (fun a ds ->
          Run.eq ~show:show_codes (List.map Diag.code ds) [];
          Run.eq ~show:string_of_int a.trust.audited 0);
      (* a shim into Atomic is forbidden, however spelled; one diagnostic per item *)
      List.iter
        (fun shim ->
          run (Printf.sprintf "(val wrap : (-> a (atomic a)) (shim %S))\n" shim) unit_fn (fun _ ds ->
              Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/forbidden-import" ];
              Run.contains (List.hd ds).message "Atomic.make is not importable"))
        [ "Atomic.make"; "Stdlib.Atomic.make"; "Stdlib__Atomic.make" ]);
  (* an .nli scheme's variable is named as the .nli writes it (par.nli: b) *)
  Run.register "send: Par.reduce's variable is the written b" (fun () ->
      let d =
        only "send/not-sendable-type"
          "(fn racy ((pool : Par.pool)) : (ref int)\n\
          \  (Par.reduce pool (lambda ((x : (ref int)) (y : (ref int))) x) (ref 0) [(ref 1) (ref 2)]))"
      in
      Run.contains d.message "`Par.reduce` requires `b` sendable");
  Run.register "trust: the prelude's audits count 0" (fun () ->
      let a = Driver.analyse ~file:"t.nl" "(fn f ((pool : Par.pool)) : (Par.promise int) (Par.spawn pool (lambda ((u : unit)) 1)))" in
      Run.eq ~show:string_of_int a.trust.audited 0;
      Run.eq ~show:string_of_int a.trust.unsafe_sendable 0)

(* GADTs graded by G-Data; a locally abstract constant is G-Var *)
let gadt_eval =
  "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n"

let init_gadt () =
  Run.register "send: a GADT value is sendable" (fun () ->
      accepted
        (Test_gadt.expr_src ^ gadt_eval
       ^ "(fn f ((pool : Par.pool)) : int (Par.join pool (Par.spawn pool (lambda ((u : unit)) (eval (Int 1))))))");
      accepted
        (Test_gadt.expr_src
       ^ "(fn g ((pool : Par.pool) (e : (expr int))) : (expr int) (Par.join pool (Par.spawn pool (lambda ((u : unit)) e))))"));
  Run.register "send: a captured locally abstract value" (fun () ->
      let prog x =
        Test_gadt.expr_src
        ^ Printf.sprintf
            "(fn one ((y : b)) : int 1)\n\
             (fn pick ((pool : Par.pool) (e : (expr a)) (x : %s)) : int\n\
            \  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one x))))) ((Add l r) 0) ((Eq l r) 0)))"
            x
      in
      ignore (only "send/unsendable-capture" (prog "a"));
      accepted (prog "(sendable a)"));
  Run.register "send: a sealed GADT is graded through its definition" (fun () ->
      accepted "(module M (sig (type (box a) sendable)) (type (box a) (gadt (Box ((x : a)) (box a)))))";
      let d = only "send/sig-grade" "(module M (sig (type (box a) sendable)) (type (box a) (gadt (Box ((r : (ref a))) (box a)))))" in
      Run.eq ~show:Fun.id d.message
        "`(box a)` is declared sendable in the signature, but constructor `Box` holds (ref a), which is local (G-Local)")

(* A constructor variable is graded only through grade-reflecting indices, and
   (sendable a) holds everywhere in the body of a fn that matches on a GADT. *)
let has_send src =
  typed src;
  if not (List.exists (fun c -> String.length c > 5 && String.sub c 0 5 = "send/") (codes src)) then
    failwith ("expected a send/* diagnostic, got " ^ show_codes (codes src))

let init_gadt_locals () =
  Run.register "send gadt: a variable under mutex, atomic or a phantom index is local" (fun () ->
      has_send ("(type (t a) (gadt (P ((x : a)) (t (mutex a)))))\n(fn f ((pool : Par.pool)) : int (let ((r (ref 0)) (v (P r))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (match v ((P x) (do (set! x 5) 1))))))))\n");
      has_send ("(type (ph a) (| Ph))\n(type (t a) (gadt (P ((x : a)) (t (ph a)))))\n(fn f ((pool : Par.pool)) : int (let ((r (ref 0)) (v (P r))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (match v ((P x) (do (set! x 5) 1))))))))\n");
      has_send ("(type (t a) (gadt (P ((x : a)) (t (mutex a)))))\n(fn bump ((v : (t (mutex (ref int))))) : int (match v ((P x) (do (set! x (+ 1 (deref x))) 1))))\n(fn f ((pool : Par.pool)) : int (let ((r (ref 0)) (v (P r))) (List.length (Par.map pool bump [v v v v]))))\n");
      has_send ("(type (t a) (gadt (A ((x : a)) (t (atomic a)))))\n(fn one ((y : b)) : int 1)\n(fn f ((pool : Par.pool)) : int (let ((v (A (ref 1)))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one v))))))\n");
      (* The control: a plain variant holding a ref is an unsendable capture. *)
      ignore (only "send/unsendable-capture" ("(type (t a) (| (P a)))\n(fn f ((pool : Par.pool)) : int (let ((r (ref 0)) (v (P r))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (match v ((P x) (do (set! x 5) 1))))))))\n")));
  Run.register "send gadt: (sendable a) in a GADT-matching fn's body" (fun () ->
      accepted ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : (sendable a))) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (let ((y x)) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one y)))))) ((Add l r) 0) ((Eq l r) 0)))\n");
      accepted ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : (sendable a))) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (let ((v (eval t))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one v)))))) ((Add l r) 0) ((Eq l r) 0)))\n");
      accepted ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : (sendable a))) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (one (Par.map pool (lambda ((z : a)) z) [x]))) ((Add l r) 0) ((Eq l r) 0)))\n");
      accepted ("(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n(fn one ((y : b)) : int 1)\n(fn tl ((pool : Par.pool) (q : (sendable a)) (v : (vec (s n) a))) : int (match v ((Cons x xs) (let ((w (Cons x xs))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one w))))))))\n");
      accepted ("(type (box a) (gadt (B ((x : a)) (box a))))\n(fn mk ((b : (box a)) (at : (atomic a))) : int (match b ((B x) 1)))\n");
      ignore (only "send/unsendable-capture" ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : a)) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one x))))) ((Add l r) 0) ((Eq l r) 0)))\n"));
      ignore (only "send/unsendable-capture" ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : a)) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (let ((y x)) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one y)))))) ((Add l r) 0) ((Eq l r) 0)))\n"));
      ignore (only "send/unsendable-capture" ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : a)) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (let ((v (eval t))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one v)))))) ((Add l r) 0) ((Eq l r) 0)))\n"));
      ignore (only "send/unsendable-capture" ("(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n(fn one ((y : b)) : int 1)\n(fn pick ((pool : Par.pool) (e : (expr a)) (x : a)) : int\n  (match e ((Int n) n) ((Bool b) 0) ((If c t f) (let ((v (eval e))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (one v)))))) ((Add l r) 0) ((Eq l r) 0)))\n")))

let init_provenance () =
  Run.register "send: a record holding Req.text crosses parallel" (fun () ->
    accepted
      "(type rq (record (path : Req.text) (n : int)))\n\
       (fn len ((r : rq)) : int (String.length (Req.unchecked (. r path))))\n\
       (fn go ((pool : Par.pool) (r : rq)) : int\n\
      \  (parallel pool (a (len r)) (b (len r)) (+ a b)))\n")

(* Lock bodies and send/par-in-lock. *)
let at (d : Diag.t) = (d.primary.span.start.line, d.primary.span.start.col)
let show_at (l, c) = Printf.sprintf "%d:%d" l c

let par_in_lock_msg = "a `Par` task inside a lock body deadlocks if the task takes the same mutex; start and join tasks outside the lock"

let init_par_in_lock () =
  Run.register "send: par-in-lock" (fun () ->
      (* a lambda body: reported at the spawn reference *)
      let d = only "send/par-in-lock" (read_fixture "par-in-lock-lambda") in
      if d.severity <> Diag.Error then failwith "not an error";
      Run.eq ~show:Fun.id d.message par_in_lock_msg;
      Run.eq ~show:show_at (at d) (4, 17);
      if not (List.exists (fun (f : Diag.fix) -> f.title = "start and join tasks outside the lock") d.fixes) then failwith "no hint";
      (* a same-file named helper called from the body, reported inside it *)
      let d = only "send/par-in-lock" (read_fixture "par-in-lock-named") in
      Run.eq ~show:show_at (at d) (2, 4);
      (* a let-bound lambda called from the body *)
      let d = only "send/par-in-lock" (read_fixture "par-in-lock-nested-fn") in
      Run.eq ~show:show_at (at d) (2, 34);
      (* a parallel form in the body: reported at the form *)
      let d = only "send/par-in-lock" (read_fixture "par-in-lock-parallel") in
      Run.eq ~show:Fun.id d.message par_in_lock_msg;
      Run.eq ~show:show_at (at d) (2, 34);
      (* a lock body in a nested module: the helper's join and spawn *)
      let ds = send_diags (read_fixture "par-in-lock-module") in
      Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/par-in-lock"; "send/par-in-lock" ];
      Run.eq ~show:(fun l -> String.concat "," (List.map show_at l)) (List.map at ds) [ (2, 36); (2, 51) ];
      (* (open Par) and bare spawn/join: resolved, not spelled *)
      let ds = send_diags (read_fixture "par-in-lock-open") in
      Run.eq ~show:show_codes (List.map Diag.code ds) [ "send/par-in-lock"; "send/par-in-lock" ];
      Run.eq ~show:(fun l -> String.concat "," (List.map show_at l)) (List.map at ds) [ (3, 35); (3, 46) ];
      (* Par outside, Par.Dls inside: nothing *)
      accepted (read_fixture "par-in-lock-ok");
      (* the function argument as a named fn, and as a partial application of one *)
      let work = "(fn work ((pool : Par.pool) (p : (Par.promise int)) (n : int)) : int\n  (+ n (Par.join pool p)))\n" in
      let d = only "send/par-in-lock" (work ^ "(fn f ((pool : Par.pool) (m : (mutex int)) (p : (Par.promise int))) : int\n  (Mutex.with_lock m (work pool p)))") in
      Run.eq ~show:show_at (at d) (2, 9);
      (* a recursive helper terminates and is reported once; two bodies reaching it report once *)
      let src =
        "(fn loop ((k : int) (pool : Par.pool) (p : (Par.promise int))) : int\n\
        \  (decreases k)\n\
        \  (if (<= k 0) (Par.join pool p) (loop (- k 1) pool p)))\n\
         (fn f ((pool : Par.pool) (m : (mutex int)) (p : (Par.promise int))) : int\n\
        \  (+ (Mutex.with_lock m (lambda (n) (loop n pool p)))\n\
        \     (Mutex.swap_lock m (lambda (n) (tuple n (loop n pool p))))))"
      in
      let d = only "send/par-in-lock" src in
      Run.eq ~show:show_at (at d) (3, 17);
      (* par-in-fiber does not follow a named function *)
      accepted
        "(fn work ((pool : Par.pool) (p : (Par.promise unit))) : unit (Par.join pool p))\n\
         (fn f ((pool : Par.pool) (p : (Par.promise unit))) : unit\n\
        \  (Eio.Fiber.both (lambda ((u : unit)) (work pool p)) (lambda ((u : unit)) ())))");
  (* a lock reached through an alias or a partial application is refused, so every
     lock section is a direct application Lock_walk sees *)
  Run.register "send: lock-not-applied" (fun () ->
      let msg =
        "`Mutex.with_lock` and `swap_lock` must be applied directly to the mutex and the body; an alias or partial application hides the lock section"
      in
      List.iter
        (fun (n, pos) ->
          let d = try only "send/lock-not-applied" (read_fixture n) with Failure m -> failwith (n ^ ": " ^ m) in
          if d.severity <> Diag.Error then failwith (n ^ ": not an error");
          Run.eq ~show:Fun.id d.message msg;
          Run.eq ~show:show_at (at d) pos;
          if not (List.exists (fun (f : Diag.fix) -> f.title = "apply `Mutex.with_lock m (lambda …)` at the use site") d.fixes) then
            failwith (n ^ ": no hint"))
        [ ("lock-not-applied-alias", (2, 13)); ("lock-not-applied-partial", (2, 14)); ("lock-not-applied-aliasnest", (2, 13)) ];
      (* swap_lock too, and (open Mutex) does not hide it *)
      ignore (only "send/lock-not-applied" "(fn f ((m : (mutex int))) : int\n  (let ((s Mutex.swap_lock)) (s m (lambda (n) (tuple n n)))))");
      ignore (only "send/lock-not-applied" "(open Mutex)\n(fn f ((m : (mutex int))) : int\n  (let ((lk (with_lock m))) (lk (lambda (n) n))))");
      (* direct applications stay clean *)
      accepted "(fn f ((m : (mutex int))) : int\n  (+ (Mutex.with_lock m (lambda (n) n)) (Mutex.swap_lock m (lambda (n) (tuple n n)))))");
  (* A non-increasing nest of declared lock levels on the direct execution path is refused. *)
  Run.register "send: lock-order" (fun () ->
      List.iter
        (fun (n, pos) ->
          let d = try only "send/lock-order" (read_fixture n) with Failure m -> failwith (n ^ ": " ^ m) in
          if d.severity <> Diag.Error then failwith (n ^ ": not an error");
          Run.eq ~show:show_at (at d) pos)
        [ ("lock-order-reversed", (4, 39)); ("lock-order-same", (3, 39)); ("lock-order-let", (4, 41)); ("lock-order-named-fn", (4, 8));
          (* a lock body applied to all its arguments but the last is completed and run by the lock *)
          ("lock-order-partial-body", (4, 13)) ];
      let d = only "send/lock-order" (read_fixture "lock-order-reversed") in
      Run.eq ~show:Fun.id d.message
        "lock level 10 taken inside a level 20 section; nested locks must strictly increase their level";
      Run.eq ~show:(String.concat "|") (List.map (fun (f : Diag.fix) -> f.title) d.fixes)
        [ "give the inner lock a higher level, or take one lock" ];
      Run.contains (only "send/lock-order" (read_fixture "lock-order-same")).message "lock level 10 taken inside a level 10 section";
      (* increasing; unknown (parameters); a spelling levelled twice; a spelling that is also a
         parameter; a lock under a lambda the section only defines: no error *)
      List.iter
        (fun n -> try accepted (read_fixture n) with Failure m -> failwith (n ^ ": " ^ m))
        [ "lock-order-ok"; "lock-order-unknown"; "lock-order-shadow"; "lock-order-param-spelling"; "lock-order-lambda-defined";
          (* a function expression that is not a lambda or a name (a call returning a
             closure), and a named val whose initialiser is not a lambda literal, run before the
             section: their locks are not on its path *)
          "lock-order-arg-expr"; "lock-order-init-expr";
          (* an under-saturated application in the section only builds a closure *)
          "lock-order-partial" ];
      (* only a literal > 0 is a level (the runtime treats <= 0 as unlevelled); with
         refinement off (as [accepted] checks) a ~level:0 is accepted, and it is unknown here *)
      accepted
        "(val a : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))\n\
         (val z : (mutex int) (Mutex.new ~level:0 (lambda ((_ : unit)) 2)))\n\
         (fn f ((_ : unit)) : int (Mutex.with_lock a (lambda (x) (+ x (Mutex.with_lock z (lambda (y) y))))))";
      (* for every binder kind: [m] is also a lambda parameter, a match pattern variable, a letrec
         parameter, a let? binder, so the levelled let [m] at 10 does not resolve *)
      let b1 g call =
        "(val k : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))\n\
         (val other : (mutex int) (Mutex.new ~level:30 (lambda ((_ : unit)) 2)))\n" ^ g
        ^ "\n(fn f ((_ : unit)) : int\n\
          \  (let ((m (Mutex.new ~level:10 (lambda ((_ : unit)) 0))))\n\
          \    (Mutex.with_lock k (lambda (x) (+ x " ^ call ^ ")))))"
      in
      List.iter
        (fun (what, src) -> try accepted src with Failure m -> failwith (what ^ ": " ^ m))
        [ ("lambda", b1 "(val g : (-> (mutex int) int) (lambda (m) (Mutex.with_lock m (lambda (y) y))))" "(g other)");
          ("match", b1 "(fn g ((o : (option (mutex int)))) : int (match o ((Some m) (Mutex.with_lock m (lambda (y) y))) (None 0)))" "(g (Some other))");
          ("letrec", b1 "(fn g ((u : unit)) : int (letrec ((h ((m : (mutex int))) (Mutex.with_lock m (lambda (y) y)))) (h other)))" "(g ())");
          ("let?", b1 "(fn g ((r : (result (mutex int) string))) : (result int string) (let? ((m r)) (Ok (Mutex.with_lock m (lambda (y) y)))))"
             "(match (g (Ok other)) ((Ok v) v) ((Error _) 0))") ];
      (* the run path: a named function only passed as a value, and a letrec only defined, are not
         on it; a recursive same-file helper called there is followed once and reported *)
      let ab =
        "(val a : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))\n\
         (val b : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 2)))\n"
      in
      accepted
        (ab ^ "(fn inner ((x : int)) : int (+ x (Mutex.with_lock b (lambda (y) y))))\n\
               (fn f ((xs : (list int))) : (list int) (Mutex.with_lock a (lambda (n) (List.map inner xs))))");
      accepted (ab ^ "(fn f ((_ : unit)) : int (Mutex.with_lock a (lambda (n) (letrec ((h (u) (Mutex.with_lock b (lambda (y) y)))) n))))");
      let d =
        only "send/lock-order"
          (ab ^ "(fn loop ((j : int)) : int\n\
                \  (decreases j)\n\
                \  (if (<= j 0) (Mutex.with_lock b (lambda (y) y)) (loop (- j 1))))\n\
                 (fn f ((_ : unit)) : int (Mutex.with_lock a (lambda (n) (loop n))))")
      in
      Run.eq ~show:show_at (at d) (5, 16);
      (* three deep: the body a nested lock call runs is on the outer section's path too, so the
         call on [c] fails both enclosing sections, one error per pair *)
      let src =
        "(val a : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 1)))\n\
         (val b : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 2)))\n\
         (val c : (mutex int) (Mutex.new ~level:5 (lambda ((_ : unit)) 3)))\n\
         (fn f ((_ : unit)) : int\n\
        \  (Mutex.with_lock a (lambda (x) (Mutex.with_lock b (lambda (y) (Mutex.with_lock c (lambda (z) z)))))))"
      in
      typed src;
      Run.eq ~show:(String.concat " / ") (List.map (fun (d : Diag.t) -> d.message) (send_diags src))
        [ "lock level 5 taken inside a level 10 section; nested locks must strictly increase their level";
          "lock level 5 taken inside a level 20 section; nested locks must strictly increase their level" ]);
  Run.register "send: lock bodies" (fun () ->
      let file src =
        match Driver.check_source ~send:false ~file:"test.nl" src with Some f, _ -> f | None, _ -> failwith "not typed"
      in
      let keys src = List.map (fun (b : Lock_walk.body) -> Lock_walk.mutex_key b.mutex) (Lock_walk.bodies (file src)) in
      let show_keys l = "[" ^ String.concat "; " (List.map (function Some k -> k | None -> "-") l) ^ "]" in
      let same l = match l with [ Some a; Some b ] when a = b -> () | _ -> failwith ("keys not equal: " ^ show_keys l) in
      (* two sections on a variable *)
      same
        (keys
           "(fn f ((m : (mutex int))) : int\n\
           \  (+ (Mutex.with_lock m (lambda (n) n)) (Mutex.swap_lock m (lambda (n) (tuple (+ n 1) n)))))");
      (* two sections on a field of the same variable *)
      let rec_ty = "(type box (record (m : (mutex int))))\n" in
      same
        (keys
           (rec_ty
          ^ "(fn f ((r : box)) : int\n\
             \  (+ (Mutex.with_lock (. r m) (lambda (n) n)) (Mutex.with_lock (. r m) (lambda (n) n))))"));
      (* the same field of different variables *)
      (match
         keys
           (rec_ty
          ^ "(fn f ((r1 : box) (r2 : box)) : int\n\
             \  (+ (Mutex.with_lock (. r1 m) (lambda (n) n)) (Mutex.with_lock (. r2 m) (lambda (n) n))))")
       with
      | [ Some a; Some b ] when a <> b -> ()
      | l -> failwith ("expected two different keys: " ^ show_keys l));
      (* the body's reachable expressions include a named helper's body *)
      let f =
        file
          "(fn helper ((n : int)) : int (+ n 41))\n(fn f ((m : (mutex int))) : int\n  (Mutex.with_lock m (lambda (n) (helper n))))"
      in
      match Lock_walk.bodies f with
      | [ b ] ->
          if not (List.exists (fun (e : Tast.expr) -> match e.e with Lit (Ast.LInt 41) -> true | _ -> false) b.exprs) then
            failwith "helper body not reached"
      | l -> failwith (Printf.sprintf "expected 1 body, got %d" (List.length l)))

(* send/lock-escape, send/unsendable-capture and
   send/not-sendable-type name the (sendable a) fix on the WRITTEN occurrence of a variable of the
   enclosing fn (var_fix); applying it rechecks clean *)
let declare_fixes (d : Diag.t) =
  List.filter (fun (f : Diag.fix) -> String.length f.title >= 9 && String.sub f.title 0 9 = "declare `") d.fixes

let replaces (f : Diag.fix) = List.filter_map (function Diag.Replace { replace; _ } -> Some replace | _ -> None) f.edits

(* [src] with every (sendable ..) fix its send diagnostics offer applied *)
let apply_declares src =
  let fixes = List.concat_map declare_fixes (send_diags src) in
  if fixes = [] then failwith "no (sendable ..) fix offered";
  let r, _ = Driver.apply_fixes (Reader.read_string ~file:"test.nl" src) (List.mapi (fun i f -> (string_of_int i, f)) fixes) in
  Fmt.format r

let lookup_src =
  "(fn lookup ((c : (mutex (Hashtbl.t k v))) (key : k)) : (option v)\n\
  \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.find? tbl key))))\n"

let store_src =
  "(fn store ((c : (mutex (Hashtbl.t k v))) (key : k) (x : v)) : unit\n\
  \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.replace tbl key x))))\n"

let first_code code src = match List.find_opt (fun (d : Diag.t) -> d.code = code) (send_diags src) with Some d -> d | None -> failwith ("no " ^ code)

let init_sendable_fixes () =
  Run.register "send: lock-escape on a fn variable offers (sendable v); applied, clean" (fun () ->
      typed lookup_src;
      let d = first_code "send/lock-escape" lookup_src in
      (match declare_fixes d with
      | [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable v)" ]; Run.eq f.applicability Diag.Maybe
      | l -> failwith (Printf.sprintf "expected one (sendable ..) fix, got %d" (List.length l)));
      let src' = apply_declares lookup_src in
      Run.contains src' "(mutex (Hashtbl.t (sendable k) (sendable v)))";
      accepted src');
  Run.register "send: unsendable-capture of a fn variable offers (sendable ..) first" (fun () ->
      typed store_src;
      let d = first_code "send/unsendable-capture" store_src in
      match d.fixes with
      | f :: _ :: _ when declare_fixes d = [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable k)"; "(sendable v)" ]
      | _ -> failwith "expected the (sendable ..) fix first, then the hint");
  Run.register "send: (sendable k)/(sendable v) written once lift G-Var" (fun () ->
      accepted
        "(fn lookup ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k)) : (option v)\n\
        \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.find? tbl key))))\n\
         (fn store ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k) (x : v)) : unit\n\
        \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.replace tbl key x))))\n";
      accepted
        "(fn lookup ((c : (mutex (Hashtbl.t k v))) (key : (sendable k))) : (option (sendable v))\n\
        \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.find? tbl key))))\n");
  Run.register "send: the sendable helper at (ref int) stays not-sendable-type" (fun () ->
      ignore
        (only "send/not-sendable-type"
           "(fn lookup ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k)) : (option v)\n\
           \  (Mutex.with_lock c (lambda (tbl) (Hashtbl.find? tbl key))))\n\
            (fn use ((c : (mutex (Hashtbl.t string (ref int))))) : (option (ref int)) (lookup c \"x\"))\n"));
  Run.register "send: a (ref a) lock result (G-Local) gets no (sendable ..) fix" (fun () ->
      let d = only "send/lock-escape" "(fn get ((c : (mutex (ref a)))) : (ref a)\n  (Mutex.with_lock c (lambda (r) r)))\n" in
      Run.eq ~show:string_of_int (List.length (declare_fixes d)) 0);
  Run.register "send: a let-generalised variable gets no (sendable ..) fix" (fun () ->
      let d =
        only "send/lock-escape"
          "(fn f ((m : (mutex int))) : int\n\
          \  (let ((g (lambda ((c : (mutex (option b)))) (Mutex.with_lock c (lambda (o) o))))) 1))\n"
      in
      Run.eq ~show:string_of_int (List.length (declare_fixes d)) 0);
  Run.register "send: a locally abstract constant: the edit is on the fn's annotation" (fun () ->
      let src =
        Test_gadt.expr_src
        ^ "(fn peek ((c : (mutex (option a))) (e : (expr a))) : (option a)\n\
          \  (match e ((Int n) None) ((Bool b) None) ((If x t f) (Mutex.with_lock c (lambda (o) o))) ((Add l r) None) ((Eq l r) None)))\n"
      in
      let d = only "send/lock-escape" src in
      (match declare_fixes d with
      | [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable a)" ]
      | _ -> failwith "expected one (sendable ..) fix");
      let src' = apply_declares src in
      Run.contains src' "(c : (mutex (option (sendable a))))";
      accepted src');
  Run.register "send: param_fix keeps the written variable name" (fun () ->
      let src = "(fn need ((y : (sendable z))) : unit ())\n(fn pass ((y : k)) : unit (need y))\n" in
      let d = only "send/not-sendable-type" src in
      (match declare_fixes d with
      | [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable k)" ]
      | _ -> failwith "expected one (sendable ..) fix");
      let src' = apply_declares src in
      Run.contains src' "(fn pass ((y : (sendable k))) : unit";
      accepted src');
  Run.register "send: the store's applied fix keeps key : k linked to the table" (fun () ->
      let src' = apply_declares store_src in
      Run.contains src' "(fn store ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k) (x : v)) : unit";
      accepted src');
  Run.register "send: a variable only in the result: the edit wraps the result occurrence" (fun () ->
      let src =
        "(fn mk ((u : unit)) : (option v)\n\
        \  (let ((c (: (Mutex.new (lambda ((u : unit)) (Hashtbl.create 8))) (mutex (Hashtbl.t int v)))))\n\
        \    (Mutex.with_lock c (lambda (t) (Hashtbl.find? t 1)))))\n"
      in
      let d = first_code "send/lock-escape" src in
      (match declare_fixes d with
      | [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable v)" ]
      | _ -> failwith "expected one (sendable ..) fix");
      let src' = apply_declares src in
      Run.contains src' "(fn mk ((u : unit)) : (option (sendable v))";
      accepted src')

(* the unit phantom kinds Tz.* and Deploy.* are sendable (audited), so a
   kind-indexed sendable type leaves a lock body; a (ref ..) around it stays local *)
let lock_get ty = Printf.sprintf "(fn get ((c : (mutex %s))) : %s\n  (Mutex.with_lock c (lambda (o) o)))\n" ty ty

let init_kinds () =
  Run.register "send kinds: (option (Tz.t Tz.utc)) leaves a lock body" (fun () -> accepted (lock_get "(option (Tz.t Tz.utc))"));
  Run.register "send kinds: (ref (Tz.t Tz.utc)) stays send/lock-escape" (fun () ->
      ignore (only "send/lock-escape" (lock_get "(ref (Tz.t Tz.utc))")));
  Run.register "send kinds: (Deploy.settings Deploy.prod): option leaves, ref stays local" (fun () ->
      accepted (lock_get "(option (Deploy.settings Deploy.prod))");
      ignore (only "send/lock-escape" (lock_get "(ref (Deploy.settings Deploy.prod))")));
  Run.register "send kinds: (option (Datetime.t Tz.utc)) leaves a lock body" (fun () ->
      accepted (lock_get "(option (Datetime.t Tz.utc))"))

(* a diagnostic's expression text shows a qualified field as written *)
let init_qual () =
  Run.register "send qual: a fix's text spells (. x M.n)" (fun () ->
      let d =
        only "send/unsendable-capture"
          "(module M (type t (record (n : int))))\n\
           (fn f ((pool : Par.pool) (x : M.t)) : int\n\
          \  (let ((c (ref (. x M.n)))) (Par.join pool (Par.spawn pool (lambda ((u : unit)) (deref c))))))\n"
      in
      if not (List.exists (fun (f : Diag.fix) -> try Run.contains f.title "(Atomic.make (. x M.n))"; true with Failure _ -> false) d.fixes) then
        failwith (String.concat " | " (List.map (fun (f : Diag.fix) -> f.title) d.fixes)))

let init_written_names () =
  Run.register "send: param_fix keeps a locally abstract parameter's written name" (fun () ->
      let src =
        Test_gadt.expr_src
        ^ "(fn need ((y : (sendable z))) : unit ())\n\
           (fn pick ((e : (expr a)) (x : a)) : unit\n\
          \  (match e ((Int n) ()) ((Bool b) ()) ((If c t f) (need x)) ((Add l r) ()) ((Eq l r) ())))\n"
      in
      let d = only "send/not-sendable-type" src in
      match declare_fixes d with
      | [ f ] -> Run.eq ~show:(String.concat ";") (replaces f) [ "(sendable a)" ]
      | _ -> failwith (String.concat " | " (List.map (fun (f : Diag.fix) -> f.title) d.fixes)));
  Run.register "send: a GADT arm-local constant gets no (sendable ..) fix" (fun () ->
      let src =
        "(type (t a) (gadt (P ((x : a)) (t (mutex a)))))\n\
         (fn f ((c : (mutex int)) (v : (t b))) : int\n\
        \  (match v ((P x) (let ((r (Mutex.with_lock c (lambda (k) x)))) 0))))\n"
      in
      typed src;
      let ds = send_diags src in
      if ds = [] then failwith "expected send diagnostics";
      List.iter (fun d -> Run.eq ~show:string_of_int (List.length (declare_fixes d)) 0) ds)
