(* Mty, moded types (spec 07 §2.3, §5). *)
open Nl
open Nl.Mty

let parse_ty s =
  match Core_parse.ty (List.hd (Reader.read_string ~file:"t" s).tops).form with
  | Ok t -> t
  | Error _ -> failwith ("parse_ty: " ^ s)

let p ?(m = []) name : Ty.path = { modpath = m; name }
let unit_ = Con (p "unit", [])
let int_ = Con (p "int", [])
let string_ = Con (p "string", [])
let pool = Con (p ~m:[ "Par" ] "pool", [])
let show = to_string

let par name =
  let m = Env.get_module (Env.prelude ()) [ "Par" ] in
  let vi = Hashtbl.find m.values name in
  (vi.Env.scheme, Option.get vi.wty)

let var_id (t : Ty.t) = match Ty.repr t with Ty.TVar { contents = Unbound (id, _) } -> id | _ -> failwith "not a var"

let variance (q : Ty.path) : Variance.variance list =
  match q.name with "ref" | "array" -> [ Inv ] | "list" | "option" | "iarray" -> [ Co ] | _ -> []

let sub = sub ~variance
let join a b = join ~variance a b
let ok = function Ok x -> x | Error _ -> failwith "join: unexpected Error"
let cb_ m = Arrow (m, [ Con ({ modpath = []; name = "int" }, []) ], Con ({ modpath = []; name = "int" }, []))
let sarrow ps r = Arrow (Sendable, ps, r)
let larrow ps r = Arrow (Local, ps, r)

let init () =
  Run.register "mty: of_written zips modes and flags" (fun () ->
      (* the written arrow against its Ty: (-> (-> unit a) (Par.promise a)) *)
      let id = Ty.fresh_id () in
      let a = Ty.TVar (ref (Ty.Unbound (id, 1))) in
      let promise x = Ty.TCon (p ~m:[ "Par" ] "promise", [ x ]) in
      let ty = Ty.TArrow (Ty.Nolabel, Ty.TArrow (Ty.Nolabel, Ty.unit_, a), promise a) in
      let w = parse_ty "(-> (sendable (-> unit (sendable a))) (Par.promise a))" in
      let expect = larrow [ sarrow [ unit_ ] (Var (id, true)) ] (Con (p ~m:[ "Par" ] "promise", [ Var (id, true) ])) in
      Run.eq ~show (of_written w ty) expect;
      (* Par.spawn's real scheme body and written type *)
      let s, w = par "spawn" in
      let id = List.hd s.vars in
      let expect =
        larrow [ pool; sarrow [ unit_ ] (Var (id, true)) ] (Con (p ~m:[ "Par" ] "promise", [ Var (id, true) ]))
      in
      Run.eq ~show (of_written w s.body) expect;
      Run.eq (to_string (of_written w s.body)) "(-> Par.pool (sendable (-> unit (sendable a))) (Par.promise (sendable a)))";
      (* an alias-typed parameter: the written name does not match the arrow shape, so [plain] *)
      let ty = Ty.TArrow (Ty.Nolabel, Ty.TArrow (Ty.Nolabel, Ty.unit_, Ty.unit_), Ty.unit_) in
      Run.eq ~show (of_written (parse_ty "(-> cb unit)") ty) (larrow [ larrow [ unit_ ] unit_ ] unit_);
      Run.eq ~show (of_written (parse_ty "(-> cb unit)") ty) (plain ty);
      (* refinements and named arguments are transparent *)
      let ty = Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.TArrow (Ty.Nolabel, Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.unit_), Ty.unit_)) in
      Run.eq ~show
        (of_written (parse_ty "(-> (n : {n : int | (<= 1 n)}) (sendable (-> {i : int | (< i n)} unit)) unit)") ty)
        (larrow [ int_; sarrow [ int_ ] unit_ ] unit_));
  Run.register "mty: sub on arrow modes" (fun () ->
      let f m = Arrow (m, [ int_ ], int_) in
      Run.eq (sub (f Sendable) (f Local)) None;
      Run.eq (sub (f Sendable) (f Sendable)) None;
      Run.eq (sub (f Local) (f Local)) None;
      Run.eq (sub (f Local) (f Sendable)) (Some { at = []; kind = `Mode });
      (* a result position *)
      Run.eq (sub (larrow [ int_ ] (f Local)) (larrow [ int_ ] (f Sendable))) (Some { at = [ 1 ]; kind = `Mode }));
  Run.register "mty: parameters are contravariant" (fun () ->
      let cb m = Arrow (m, [ unit_ ], unit_) in
      let f m = larrow [ cb m ] unit_ in
      Run.eq (sub (f Local) (f Sendable)) None;
      Run.eq (sub (f Sendable) (f Local)) (Some { at = [ 0 ]; kind = `Demand });
      (* an n-ary arrow and its curried spelling are each ⊑ the other when no inner arrow demands
         anything (Mty keeps the written arity; sub is arity-aware) *)
      let g2 = larrow [ int_; cb Sendable ] unit_ in
      let g1 = larrow [ int_ ] (larrow [ cb Sendable ] unit_) in
      Run.eq (sub g2 g1) None;
      Run.eq (sub g1 g2) None;
      Run.eq (sub (larrow [ int_; cb Sendable ] unit_) (larrow [ int_; cb Local ] unit_))
        (Some { at = [ 1 ]; kind = `Demand }));
  Run.register "mty: (sendable a) on the value but not the target fails Var" (fun () ->
      let f b = larrow [ Var (1, b) ] (Var (1, b)) in
      Run.eq (sub (f true) (f false)) (Some { at = [ 0 ]; kind = `Var });
      Run.eq (sub (f false) (f true)) None;
      Run.eq (sub (f true) (f true)) None);
  Run.register "mty: invariant constructor arguments" (fun () ->
      let r m = Con (p "ref", [ Arrow (m, [ int_ ], int_) ]) in
      Run.eq (sub (r Sendable) (r Local)) (Some { at = [ 0 ]; kind = `Mode });
      Run.eq (sub (r Local) (r Sendable)) (Some { at = [ 0 ]; kind = `Mode });
      (* an unknown path is invariant *)
      let u m = Con (p "mystery", [ Arrow (m, [ int_ ], int_) ]) in
      Run.eq (sub (u Sendable) (u Local)) (Some { at = [ 0 ]; kind = `Mode });
      let l m = Con (p "list", [ Arrow (m, [ int_ ], int_) ]) in
      Run.eq (sub (l Sendable) (l Local)) None;
      Run.eq (sub (l Local) (l Sendable)) (Some { at = [ 0 ]; kind = `Mode });
      Run.eq (sub (Tuple [ int_; Arrow (Local, [ int_ ], int_) ]) (Tuple [ int_; Arrow (Sendable, [ int_ ], int_) ]))
        (Some { at = [ 1 ]; kind = `Mode }));
  Run.register "mty: join" (fun () ->
      let pr = int_ and r = int_ in
      Run.eq ~show (ok (join (sarrow [ pr ] r) (larrow [ pr ] r))) (larrow [ pr ] r);
      Run.eq ~show (ok (join (sarrow [ pr ] r) (sarrow [ pr ] r))) (sarrow [ pr ] r);
      let cb m = Arrow (m, [ unit_ ], unit_) in
      Run.eq ~show (ok (join (larrow [ cb Sendable ] unit_) (larrow [ cb Local ] unit_))) (larrow [ cb Sendable ] unit_);
      Run.eq ~show (ok (join (Var (3, false)) (Var (3, true)))) (Var (3, true));
      (* join is an upper bound of both *)
      let a = sarrow [ cb Local ] (cb Sendable) and b = larrow [ cb Sendable ] (cb Local) in
      let j = ok (join a b) in
      Run.eq (sub a j) None;
      Run.eq (sub b j) None;
      (* covariant constructor arguments join *)
      let l m = Con (p "list", [ cb m ]) in
      Run.eq ~show (ok (join (l Sendable) (l Local))) (l Local));
  Run.register "mty: join keeps (sendable a) under parameters" (fun () ->
      let a = larrow [ Var (1, true) ] int_ and b = larrow [ Var (1, false) ] int_ in
      let j = ok (join a b) in
      Run.eq ~show j a;
      Run.eq (sub a j) None;
      Run.eq (sub b j) None);
  Run.register "mty: join of differing invariant arguments or arities is Error" (fun () ->
      let r m = Con (p "ref", [ cb_ m ]) in
      Run.eq (join (r Sendable) (r Local)) (Error { at = [ 0 ]; kind = `Inv });
      Run.eq ~show (ok (join (r Sendable) (r Sendable))) (r Sendable);
      Run.eq (join (larrow [ int_; int_ ] int_) (larrow [ int_ ] (larrow [ int_ ] int_))) (Error { at = []; kind = `Arity }));
  Run.register "mty: sub is arity-aware" (fun () ->
      let target = sarrow [ int_; unit_ ] unit_ in
      (* a curried lambda (lambda (x) (lambda (u) ..captures a fresh ref..)) has a Local inner arrow *)
      Run.eq (sub (sarrow [ int_ ] (larrow [ unit_ ] unit_)) target) (Some { at = [ 1 ]; kind = `Mode });
      Run.eq (sub (sarrow [ int_ ] (sarrow [ unit_ ] unit_)) target) None;
      (* n-ary Sendable value against a curried target *)
      Run.eq (sub target (sarrow [ int_ ] (sarrow [ unit_ ] unit_))) (Some { at = [ 1 ]; kind = `Mode });
      Run.eq (sub target (sarrow [ int_ ] (larrow [ unit_ ] unit_))) None;
      Run.eq (sub target target) None;
      Run.fails (fun () -> sub (Arrow (Local, [], int_)) int_);
      Run.fails (fun () -> bind (Arrow (Local, [], int_)) int_));
  Run.register "mty: (sendable <alias of an arrow>) is Sendable" (fun () ->
      let ty = Ty.TArrow (Ty.Nolabel, Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.int_), Ty.unit_) in
      Run.eq ~show (of_written (parse_ty "(-> (sendable cb) unit)") ty) (larrow [ sarrow [ int_ ] int_ ] unit_));
  Run.register "mty: bind and subst round-trip" (fun () ->
      let s, w = par "map" in
      let scheme = of_written w s.body in
      let a, b = match s.vars with [ a; b ] -> (a, b) | _ -> failwith "Par.map: two variables" in
      (* (Par.map pool score ws) with score : (-> string int), ws : (list string) *)
      let inst =
        larrow [ pool; plain (Ty.TArrow (Ty.Nolabel, Ty.string_, Ty.int_)); Con (p "list", [ string_ ]) ] (Con (p "list", [ int_ ]))
      in
      let m = bind scheme inst in
      Run.eq (List.assoc_opt a m) (Some string_);
      Run.eq (List.assoc_opt b m) (Some int_);
      Run.eq ~show (subst m scheme)
        (larrow [ pool; sarrow [ string_ ] int_; Con (p "list", [ string_ ]) ] (Con (p "list", [ int_ ])));
      (* first binding wins *)
      Run.eq (bind (Tuple [ Var (9, false); Var (9, false) ]) (Tuple [ int_; string_ ])) [ (9, int_) ];
      (* arity-aware: a curried scheme against an n-ary instance and vice versa *)
      Run.eq (bind (larrow [ Var (1, false) ] (larrow [ Var (2, false) ] (Var (3, false)))) (larrow [ int_; string_ ] unit_))
        [ (1, int_); (2, string_); (3, unit_) ];
      Run.eq (bind (larrow [ Var (1, false); Var (2, false) ] (Var (3, false))) (larrow [ int_ ] (larrow [ string_ ] unit_)))
        [ (1, int_); (2, string_); (3, unit_) ];
      Run.eq (to_string scheme) "(-> Par.pool (sendable (-> (sendable a) (sendable b))) (list (sendable a)) (list (sendable b)))")

(* a written alias is zipped through its written body. *)
let init_alias () =
  Run.register "mty: of_written expands a written alias of an n-ary arrow" (fun () ->
      let ty = Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.int_)) in
      let expand q n args =
        match (q, n, args) with
        | [], "cb", [] -> Some (parse_ty "(-> int int int)")
        | [], "pair", [ a ] -> Some (Ast.TTuple [ a; a ])
        | _ -> None
      in
      (* the alias name parses as a lowercase name (TVar "cb"); unexpanded it is plain and curried *)
      Run.eq ~show (of_written (parse_ty "(sendable cb)") ty) (sarrow [ int_ ] (larrow [ int_ ] int_));
      Run.eq ~show (of_written ~expand (parse_ty "(sendable cb)") ty) (sarrow [ int_; int_ ] int_);
      Run.eq ~show (of_written ~expand (Ast.TVar "cb") ty) (larrow [ int_; int_ ] int_);
      (* a parameterised alias: its parameters substituted, (sendable ..) inside the argument kept *)
      let cb = Ty.TArrow (Ty.Nolabel, Ty.int_, Ty.int_) in
      Run.eq ~show
        (of_written ~expand (parse_ty "(pair (sendable (-> int int)))") (Ty.TTuple [ cb; cb ]))
        (Tuple [ sarrow [ int_ ] int_; sarrow [ int_ ] int_ ]))
