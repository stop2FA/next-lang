(* The target pass. Reads [Tast]; never rewrites it. See target_check.mli. *)

open Tast

let clip n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "\xe2\x80\xa6"

let target_attr attrs = List.find_map (function Nli.Target t -> Some t | _ -> None) attrs

(* the prelude modules with no faithful melange runtime, and why. Decimal, the
   time modules, Idem and Hash are not listed: they run under melange (over Nl_rt.Wide, SHA-256 over
   Int32, hashes per target) *)
let melange_modules =
  [ ("Eio", "`Eio` is the ocaml target's capability root; a melange program's root is `Ui.env`") ]
  @ [ ("Sql", "`Sql` needs Postgres (pgx), which has no melange runtime");
      ("Mssql", "`Mssql` needs SQL Server (nl_rt.tds), which has no melange runtime");
      ("Web", "`Web` is the HTTP server half over Eio, which has no melange runtime");
      ("Par", "`Par` needs OCaml domains, which have no melange runtime");
      ("Mutex", "`Mutex` guards OCaml domains, which have no melange runtime");
      ("Stream", "`Stream` needs the Eio runtime; no melange form");
      ("Lazy", "`Lazy` uses Stdlib.Mutex; no melange form");
      ("Gen", "`Gen` needs QCheck2, which has no melange runtime; property tests run under the ocaml target");
      ("Yojson", "`Yojson` has no melange runtime; decode request JSON with `Req.json?` and `(derive of-req-json)`");
      ("Sexp", "`Sexp` needs sexplib0, which has no melange runtime");
      (* the user-facing Format module; the show deriver's Nl_rt.Pp is tabled separately *)
      ("Format", "`Format` has no melange runtime; to print a value, derive show and call its `show-` function");
      ("Regex", "`Regex` needs re, which has no melange build");
      ("Https", "the outbound HTTPS client over Eio and TLS has no melange runtime") ]

(* the (target ocaml) items whose OCaml type carries a wide count as an int *)
let wide_items =
  [ "Instant.of-unix-us"; "Instant.to-unix-us"; "Instant.of-unix-ms"; "Instant.to-unix-ms"; "Instant.of-unix-seconds";
    "Instant.to-unix-seconds"; "Duration.of-us"; "Duration.to-us" ]

(* the Decimal helpers whose total refined results exceed 32 bits *)
let wide_decimal_items = [ "Decimal.mul-bp"; "Decimal.mul-bp-ticks"; "Decimal.notional" ]

let last_of n = match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n

(* the message for [name] (a dotted nl path), an item of the other target than [target] *)
let item_message ~target name =
  match target with
  | Target.Ocaml -> (
      match name with
      | "Ui.run" -> "`Ui.run` needs `--target melange`; under the ocaml target, run the program with `Ui.Test`"
      | "Ui.env" -> "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`"
      | n -> Printf.sprintf "`%s` needs `--target melange`" (clip 60 n))
  | Target.Melange -> (
      match name with
      | "Hashtbl.fold" | "Hashtbl.iter" ->
          Printf.sprintf "`Hashtbl.%s` visits in hash order, which differs under melange; use `Hashtbl.to-list` (sorted)" (last_of name)
      | "Secret.of-env?" -> "`Secret.of-env?` reads the process environment, which a browser does not have"
      | "Deploy.select" -> "`Deploy.select` reads the process environment; the browser has none"
      | "Float.to_fixed" -> "`Float.to_fixed` rounds differently under melange (JavaScript `toFixed` rounds half up and throws past 100 digits)"
      | "Req.text-to-sql" -> "`Req.text-to-sql` builds a `Sql.value`; `Sql` has no melange runtime"
      | "prerr_endline" | "Stdlib.prerr_endline" -> "`prerr_endline` writes bytes the browser console shows as Latin-1; use `Ui.log`"
      | n when String.starts_with ~prefix:"Ui.Test." n -> "`Ui.Test` runs under the ocaml target; a melange program runs in the browser with `Ui.run`"
      | n when List.mem n wide_items && String.starts_with ~prefix:"of-" (last_of n) ->
          Printf.sprintf "`%s` takes a wide count as a 32-bit `int` under melange; use `Instant.of-float-seconds?`, `Instant.parse?` or `Duration.of-ms`" (clip 30 n)
      | n when List.mem n wide_items ->
          Printf.sprintf "`%s` exposes a wide count as a 32-bit `int` under melange; use `Instant.to-float-seconds`, `Duration.to-ms` or `Datetime`" (clip 30 n)
      | n when List.mem n wide_decimal_items ->
          Printf.sprintf "`%s` can exceed 32 bits under melange; use `Decimal.mul-div-floor` (an option)" (clip 30 n)
      | n -> Printf.sprintf "`%s` exists under the ocaml target only" (clip 60 n))

let other = function Target.Ocaml -> "melange" | Target.Melange -> "ocaml"

(* a prelude symbol at module path [mp] with its own (target ..) [tgt]: its message under [target], if refused *)
let refused ~target mp name tgt =
  if tgt = Some (other target) then Some (item_message ~target (String.concat "." (mp @ [ name ])))
  else
    match (target, mp) with
    | Target.Melange, m :: _ -> List.assoc_opt m melange_modules
    | _ -> None

let refused_value ~target mp name (v : Env.value_info) = refused ~target mp name (target_attr v.attrs)

let deriver_message d =
  Printf.sprintf "`(derive %s)` has no melange runtime; under `--target melange` derive show, eq, compare, hash, of-req-json, to-req-json or route-params" (clip 20 d)

let require_message ~target l =
  match target with
  | Target.Melange -> Printf.sprintf "library `%s` has no melange build; it exists under the ocaml target only" (clip 60 l)
  | Target.Ocaml -> Printf.sprintf "library `%s` is a melange library; it needs `--target melange`" (clip 60 l)

(* the prelude's vals by (module path, ml_name) -> name, and by ml_name alone; its types by path -> ttarget *)
let tables =
  lazy
    (let vals = Hashtbl.create 512 and by_ml = Hashtbl.create 512 and tys = Hashtbl.create 128 in
     let rec go mp (m : Env.modenv) =
       Hashtbl.iter
         (fun n (v : Env.value_info) ->
           Hashtbl.replace vals (mp, v.ml_name) n;
           if not (Hashtbl.mem by_ml v.ml_name) then Hashtbl.replace by_ml v.ml_name (mp, n))
         m.values;
       Hashtbl.iter (fun n (d : Env.tydecl) -> Hashtbl.replace tys (mp, n) d.ttarget) m.types;
       Hashtbl.iter (fun n sub -> go (mp @ [ n ]) sub) m.modules
     in
     go [] (Env.prelude ());
     (vals, by_ml, tys))

(* the message of a prelude type at [mp], [n] under [target], if refused *)
let ty_msg ~target mp n =
  let _, _, tys = Lazy.force tables in
  match Hashtbl.find_opt tys (mp, n) with Some tgt -> refused ~target mp n tgt | None -> None

(* the messages of the refused prelude types named in a resolved type *)
let rec ty_syms ~target (t : Ty.t) acc =
  match Ty.repr t with
  | Ty.TVar _ -> acc
  | TCon (p, args) ->
      let acc = match ty_msg ~target p.modpath p.name with Some m -> m :: acc | None -> acc in
      List.fold_left (fun a x -> ty_syms ~target x a) acc args
  | TTuple ts -> List.fold_left (fun a x -> ty_syms ~target x a) acc ts
  | TArrow (_, a, b) -> ty_syms ~target b (ty_syms ~target a acc)
  | TRow r -> List.fold_left (fun a (_, p) -> match p with Some p -> ty_syms ~target p a | None -> a) acc (Ty.view_row r).tags

(* a written type: [look] resolves a written (module path, name) to its message, opens included *)
let rec ast_syms ~look (t : Ast.ty) acc =
  let go = ast_syms ~look in
  match t with
  | Ast.TName (mp, n, args) ->
      let acc = match look mp n with Some m -> m :: acc | None -> acc in
      List.fold_left (fun a x -> go x a) acc args
  (* a bare lowercase name is written as a variable; under an open it may name the module's type *)
  | TVar v -> ( match look [] v with Some m -> m :: acc | None -> acc)
  | TTuple ts -> List.fold_left (fun a x -> go x a) acc ts
  | TArrow (ps, r) -> go r (List.fold_left (fun a (_, x) -> go x a) acc ps)
  | TRefine (_, x, _) | TSendable x -> go x acc
  | TResult (x, Ast.RowType y) -> go y (go x acc)
  | TResult (x, Row rs) -> List.fold_left (fun a (_, ts) -> List.fold_left (fun a x -> go x a) a ts) (go x acc) rs

let unwrap_def ~look (d : Ast.tydef) acc =
  let go = ast_syms ~look in
  match d with
  | Ast.Variant (cs, inl) ->
      let acc = List.fold_left (fun a (_, ts) -> List.fold_left (fun a x -> go x a) a ts) acc cs in
      List.fold_left (fun a (_, fs) -> List.fold_left (fun a (f : Ast.field) -> go f.fty a) a fs) acc inl
  | Record fs -> List.fold_left (fun a (f : Ast.field) -> go f.fty a) acc fs
  | Alias t -> go t acc
  | Gadt _ -> acc

(* one top-level item: [found] are (message, loc, path) in order of first occurrence; one diagnostic per
   message (a symbol, or the module or group it falls under) *)
let report acc (found : (string * Loc.span * int list) list) =
  let seen = ref [] in
  List.iter
    (fun (m, loc, path) ->
      if not (List.mem m !seen) then (
        seen := m :: !seen;
        acc := Diag.make ~code:"emit/target-unsupported" ~span:loc ~path m :: !acc))
    found

(* a prelude val reference: its message under [target], if refused *)
let var_msg ~target mp (vi : Env.value_info) =
  let vals, by_ml, _ = Lazy.force tables in
  let mp, name =
    match Hashtbl.find_opt vals (mp, vi.ml_name) with
    | Some n -> (mp, n)
    | None -> ( match Hashtbl.find_opt by_ml vi.ml_name with Some (m, n) -> (m, n) | None -> (mp, vi.ml_name))
  in
  refused_value ~target mp name vi

(* [main] is the program's root; its single parameter is the target's capability *)
let main_message = function
  | Target.Melange -> "under `--target melange`, `main` takes `Ui.env`, not `Eio.env`: the browser is a melange program's root"
  | Target.Ocaml -> "`main` takes `Ui.env` only under `--target melange`; an ocaml program's `main` takes `Eio.env`"

(* the other target's root type: [Eio.env] under melange, [Ui.env] under ocaml *)
let other_root ~target t =
  match (target, Ty.repr t) with
  | Target.Melange, Ty.TCon ({ modpath = [ "Eio" ]; name = "env" }, []) | Target.Ocaml, Ty.TCon ({ modpath = [ "Ui" ]; name = "env" }, []) -> true
  | _ -> false

let main_other ~target (fn : fn) = fn.name = "main" && match fn.params with [ (_, t) ] -> other_root ~target t | _ -> false

let int_message n = Printf.sprintf "integer literal %d is outside the melange int range -2147483648..2147483647" n

(* the integer atoms of a refinement predicate (or any written s-expression) *)
let rec sexp_ints (x : Sexp.t) acc =
  match x.node with
  | Sexp.Atom (Sexp.Int, s) -> ( match Sexp.int_value s with Some n -> (n, x.span, x.path) :: acc | None -> acc)
  | Atom _ -> acc
  | List (_, xs) -> List.fold_left (fun a y -> sexp_ints y a) acc xs

(* the integer atoms of the refinement predicates in a written type *)
let rec ty_ints (t : Ast.ty) acc =
  match t with
  | Ast.TName (_, _, args) | TTuple args -> List.fold_left (fun a x -> ty_ints x a) acc args
  | TVar _ -> acc
  | TArrow (ps, r) -> ty_ints r (List.fold_left (fun a (_, x) -> ty_ints x a) acc ps)
  | TRefine (_, x, p) -> sexp_ints p (ty_ints x acc)
  | TSendable x -> ty_ints x acc
  | TResult (x, Ast.RowType y) -> ty_ints y (ty_ints x acc)
  | TResult (x, Row rs) -> List.fold_left (fun a (_, ts) -> List.fold_left (fun a x -> ty_ints x a) a ts) (ty_ints x acc) rs

let tydef_tys (d : Ast.tydef) =
  match d with
  | Ast.Variant (cs, inl) -> List.concat_map snd cs @ List.concat_map (fun (_, fs) -> List.map (fun (f : Ast.field) -> f.fty) fs) inl
  | Record fs -> List.map (fun (f : Ast.field) -> f.fty) fs
  | Alias t -> [ t ]
  | Gadt cs -> List.concat_map (fun (c : Ast.gctor) -> List.map snd c.gargs @ [ c.gresult ]) cs

(* the written types of a user .nli item *)
let nli_item_tys = function Nli.NVal { ty; _ } -> [ ty ] | NType { def = Some d; _ } -> tydef_tys d | NType _ -> []

(* the written types the typed tree drops, each at its binder: lambda and letrec parameter
   annotations and pattern annotations, in the core program *)
let core_written (tops : Ast.top list) : (Loc.span * int list * Ast.ty) list =
  let acc = ref [] in
  let add (i : Ast.ident) = function Some t -> acc := (i.loc, i.ipath, t) :: !acc | None -> () in
  let rec pat (e : Ast.expr) (p : Ast.pat) =
    match p with
    | Ast.PWild | PVar _ | PLit _ | PRecord _ -> ()
    | PCtor (_, _, ps) | PList ps | PTuple ps | POr ps -> List.iter (pat e) ps
    | PCons (a, b) -> pat e a; pat e b
    | PAs (p, _) -> pat e p
    | PAnnot (p, t) -> acc := (e.loc, e.path, t) :: !acc; pat e p
  in
  let rec expr (e : Ast.expr) =
    match e.e with
    | Ast.ELit _ | EVar _ | ETodo _ | EUnreachable | EAssert _ | EAssume _ -> ()
    | ECtor (_, _, xs) | EList xs | ETuple xs | EDo xs -> List.iter expr xs
    | EApp (x, xs) -> List.iter expr (x :: xs)
    | ELabel (_, x) | EField (x, _) | EAnnot (x, _) | EDeref x | ERef x | EUnsafeSendable (x, _) -> expr x
    | ERecord fs -> List.iter (fun (_, x) -> expr x) fs
    | EUpdate (x, fs) -> expr x; List.iter (fun (_, y) -> expr y) fs
    | ESet (a, b) -> expr a; expr b
    | ELambda (ps, _, b) -> List.iter (fun (i, t) -> add i t) ps; expr b
    | ELet (bs, b) | ELetQ (bs, b) -> List.iter (fun (p, x) -> pat e p; expr x) bs; expr b
    | ELetrec (fs, b) -> List.iter (fun (_, ps, _, x) -> List.iter (fun (i, t) -> add i t) ps; expr x) fs; expr b
    | EIf (a, b, c) -> expr a; expr b; expr c
    | EMatch (s, cls) -> expr s; List.iter (fun (c : Ast.clause) -> pat e c.cpat; Option.iter expr c.guard; expr c.body) cls
    | EParallel (a, bs, b) -> expr a; List.iter (fun (_, x) -> expr x) bs; expr b
  in
  let rec top (t : Ast.top) =
    match t.t with
    | Ast.Fn { body; _ } | Val { body; _ } | Measure { body; _ } | Pred { body; _ } | Qualifier { body; _ } | Invariant { body; _ }
    | Test (_, body) | TestIo (_, body) | Example body ->
        expr body
    | Property (_, bs, body) -> List.iter (fun (_, x) -> expr x) bs; expr body
    | Module { body; _ } | Functor { body; _ } -> List.iter top body
    | _ -> ()
  in
  List.iter top tops;
  List.rev !acc

(* under melange, every integer literal outside the 32-bit range: in expressions and patterns
   (bodies, contracts, defaults, predicates), in the refinement predicates of every written type (fn, val,
   measure, type, sig and file-sig items, annotations, lambda and letrec parameters, imported .nli items,
   at the import) and in (decreases ..). One diagnostic per literal occurrence. *)
let ints ~core (f : file) : Diag.t list =
  let lo, hi = Target.int_range Target.Melange in
  let found = ref [] in
  let lit n (loc : Loc.span) path = if n < lo || n > hi then found := (n, loc, path) :: !found in
  let rec pat (x : expr) i (p : pat) =
    match p with
    | PLit (Ast.LInt n) -> lit n x.loc (x.path @ [ i ])
    | PWild | PVar _ | PLit _ | PRecord _ -> ()
    | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.iter (pat x i) ps
    | PCons (a, b) -> pat x i a; pat x i b
    | PAs (p, _) -> pat x i p
  in
  let expr e =
    Infer.iter_expr
      (fun (x : expr) ->
        match x.e with
        | Lit (Ast.LInt n) -> lit n x.loc x.path
        | Match (_, cls) -> List.iteri (fun i (c : clause) -> pat x i c.pat) cls
        | Let (bs, _) -> List.iteri (fun i (p, _) -> pat x i p) bs
        | LetQ { binds; _ } -> List.iteri (fun i (p, _, _) -> pat x i p) binds
        | _ -> ())
      e
  in
  let wty t = List.iter (fun (n, loc, path) -> lit n loc path) (ty_ints t []) in
  let tydef d = List.iter wty (tydef_tys d) in
  let rec sig_item = function
    | SigVal (_, _, { wty = t; _ }) -> wty t
    | SigType (_, _, Some d, _, _) -> tydef d
    | SigType _ -> ()
    | SigMeasure (_, _, ps, r) -> List.iter wty (r :: ps)
    | SigInvariant { wbinder; body; _ } -> wty wbinder; expr body
  and fn (g : fn) =
    expr g.body;
    List.iter (fun (_, c) -> expr c) g.contracts;
    List.iter (function POptional (_, Some d) -> expr d | _ -> ()) g.labels;
    List.iter wty (g.rret :: g.rparams);
    List.iter (function Ast.Decreases s -> List.iter (fun (n, loc, path) -> lit n loc path) (sexp_ints s []) | _ -> ()) g.attrs
  and top = function
    | TFn gs -> List.iter fn gs
    | TMeasure g -> fn g
    | TPred { body; _ } | TQualifier { body; _ } | TInvariant { body; _ } | TTest (_, body) | TTestIo (_, body) -> expr body
    | TVal { rty; body; _ } -> wty rty; expr body
    | TType ds -> List.iter (fun (d : Ast.tydecl) -> tydef d.tdef) ds
    | TModule { sg; body; _ } -> Option.iter (List.iter sig_item) sg; List.iter top body
    | TFunctor { params; sg; body; _ } ->
        List.iter (fun (_, _, items) -> List.iter sig_item items) params;
        Option.iter (List.iter sig_item) sg;
        List.iter top body
    | TSig { items; _ } -> List.iter sig_item items
    | TProperty { binds; body; _ } -> List.iter (fun (_, b) -> expr b) binds; expr body
    | TModuleApp _ | TOpen _ -> ()
  in
  List.iter top f.tops;
  Option.iter (List.iter sig_item) f.file_sig;
  List.iter (fun (_, t) -> wty t) f.annots;
  List.iter (fun (_, _, t) -> wty t) (core_written core);
  List.iter (fun (_, (d : Ast.tydecl)) -> tydef d.tdef) f.nli_aliases;
  (* an imported .nli's literals, at the import *)
  List.iter
    (fun (i : import) ->
      let loc, path = i.isite in
      List.iter
        (fun it ->
          List.iter (fun t -> List.iter (fun (n, _, _) -> lit n loc path) (ty_ints t [])) (nli_item_tys it))
        i.iitems)
    f.imports;
  (* a literal reached twice (a contract both typed and written, a copied node) is one occurrence *)
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun (n, (loc : Loc.span), path) ->
      let k = (loc.file, loc.start.off, loc.stop.off, path, n) in
      if Hashtbl.mem seen k then None
      else (
        Hashtbl.replace seen k ();
        Some (Diag.make ~code:"emit/target-int" ~span:loc ~path (int_message n))))
    (List.rev !found)

let check_file ~target ~site ?(core = []) (f : file) : Diag.t list =
  let acc = ref [] in
  (* a node a deriver generated: the deriver diagnostic covers it *)
  let derived path = match site path with Some (m, _) -> String.starts_with ~prefix:"derive/" m | None -> false in
  let report found = report acc (List.filter (fun (_, _, p) -> not (derived p)) found) in
  let syms t = List.rev (ty_syms ~target t []) in
  (* a refinement alias (Decimal.cents) resolves to its base type, so written types are
     scanned too; a bare name resolves through the file's opens unless the file declares it *)
  let opens = ref [] and declared = ref [] in
  let rec scan (t : top) =
    match t with
    | TOpen (mp, _) -> opens := mp :: !opens
    | TType ds -> List.iter (fun (d : Ast.tydecl) -> declared := d.tname.name :: !declared) ds
    | TModule { body; _ } | TFunctor { body; _ } -> List.iter scan body
    | _ -> ()
  in
  List.iter scan f.tops;
  let _, _, ptys = Lazy.force tables in
  let look mp n =
    if Hashtbl.mem ptys (mp, n) then ty_msg ~target mp n
    else if mp = [] && List.mem n !declared then None
    else List.find_map (fun o -> ty_msg ~target (o @ mp) n) !opens
  in
  let asyms t = List.rev (ast_syms ~look t []) in
  (* every use, under melange, of a value whose typed catch row holds an ocaml-only table
     tag, whatever (target ..) the value carries (a user .nli's target attribute is not enforced) *)
  let catch_target (x : expr) =
    match x.e with
    | Var { nli = Some vi; _ } when target = Target.Melange && not (derived x.path) -> (
        match Env.catch_kind vi with
        | Some (`Row specs) -> (
            match
              List.find_opt
                (fun (t, p, _) -> p = None && match Catch_table.find t with Some e -> e.targets = Catch_table.Ocaml | None -> false)
                specs
            with
            | Some (t, _, _) ->
                acc := Diag.make ~code:"nli/catch-target" ~span:x.loc ~path:x.path (Printf.sprintf "`%s` exists only natively; this file targets melange" t) :: !acc
            | None -> ())
        | _ -> ())
    | _ -> ()
  in
  (* a path tag's head module, as printed in the arm, is shadowed by a module this file
     defines (at any depth: an opened one is among them, and a functor's parameters) or opens, by its emitted name (a user [Unix] is
     [Unix_], {!Mlname.user_module}); refused at every use, under both targets *)
  let shadowing =
    let rec defs (t : top) =
      match t with
      | TModule { ml; body; _ } -> Mlname.user_module ml :: List.concat_map defs body
      | TFunctor { ml; params; body; _ } ->
          (Mlname.user_module ml :: List.map (fun (p, _, _) -> Mlname.user_module p) params) @ List.concat_map defs body
      | TModuleApp { ml; _ } -> [ Mlname.user_module ml ]
      | TOpen (h :: _, _) when not (List.mem h Nli.prelude_modules) -> [ Mlname.user_module h ]
      | _ -> []
    in
    List.concat_map defs f.tops
  in
  let catch_shadow (x : expr) =
    match x.e with
    | Var { nli = Some vi; _ } when shadowing <> [] && not (derived x.path) -> (
        match Env.catch_kind vi with
        | Some (`Row specs) -> (
            match
              List.find_map
                (fun (_, p, _) -> match Option.map (String.split_on_char '.') p with Some (h :: _ :: _) when List.mem h shadowing -> Some h | _ -> None)
                specs
            with
            | Some h ->
                acc :=
                  Diag.make ~code:"nli/catch-shape" ~span:x.loc ~path:x.path ~expected:"a path tag whose module this file does not shadow"
                    (Printf.sprintf "`%s` is shadowed by a module of this file" (Nli.clip 40 h))
                  :: !acc
            | None -> ())
        | _ -> ())
    | _ -> ()
  in
  let body_syms (e : expr) =
    let found = ref [] in
    Infer.iter_expr
      (fun (x : expr) ->
        catch_target x;
        catch_shadow x;
        (match x.e with
         | Var { nli = Some vi; path; _ } when vi.origin = `Prelude -> (
             match var_msg ~target path vi with Some m -> found := (m, x.loc, x.path) :: !found | None -> ())
         | _ -> ());
        (* a Var's own type is its symbol's signature; the symbol is the root cause *)
        match x.e with
        | Var _ -> ()
        | _ -> List.iter (fun s -> found := (s, x.loc, x.path) :: !found) (syms x.ty))
      e;
    List.rev !found
  in
  let tys loc path ts = List.concat_map (fun t -> List.map (fun s -> (s, loc, path)) (syms t)) ts in
  let wtys loc path ts = List.concat_map (fun t -> List.map (fun s -> (s, loc, path)) (asyms t)) ts in
  (* a top-level [main] whose parameter is the other target's root; at the parameter when the
     core program has it. Its parameter type is not reported again. *)
  let main_site (b : expr) =
    let at =
      List.find_map
        (fun (t : Ast.top) -> match t.t with Ast.Fn { name; params = [ (p, _) ]; _ } when name.name = "main" -> Some (p.loc, p.ipath) | _ -> None)
        core
    in
    Option.value at ~default:(b.loc, b.path)
  in
  let rec top ?(toplevel = false) (t : top) =
    match t with
    | TFn fs ->
        List.iter
          (fun (fn : fn) ->
            let b = fn.body in
            let main = toplevel && main_other ~target fn in
            let drop l = if main then List.tl l else l in
            (if main && not (derived b.path) then
               let loc, path = main_site b in
               acc := Diag.make ~code:"emit/target-main" ~span:loc ~path (main_message target) :: !acc);
            report (tys b.loc b.path (drop (List.map snd fn.params) @ [ fn.ret ]) @ wtys b.loc b.path (drop fn.rparams @ [ fn.rret ]) @ body_syms b
                    @ List.concat_map (fun (_, c) -> body_syms c) fn.contracts))
          fs
    | TMeasure fn ->
        report (tys fn.body.loc fn.body.path (List.map snd fn.params @ [ fn.ret ]) @ wtys fn.body.loc fn.body.path (fn.rparams @ [ fn.rret ])
                @ body_syms fn.body)
    | TVal { ty; rty; body; _ } -> report (tys body.loc body.path [ ty ] @ wtys body.loc body.path [ rty ] @ body_syms body)
    | TTest (_, b) | TTestIo (_, b) -> report (body_syms b)
    | TType ds ->
        List.iter
          (fun (d : Ast.tydecl) ->
            let gadt =
              match d.tdef with
              | Ast.Gadt cs ->
                  List.concat_map
                    (fun (c : Ast.gctor) ->
                      let ss = List.fold_left (fun a (_, t) -> ast_syms ~look t a) [] c.gargs in
                      List.map (fun s -> (s, c.gloc, c.gpath)) (List.rev (ast_syms ~look c.gresult ss)))
                    cs
              | _ -> []
            in
            report (List.map (fun s -> (s, d.tname.loc, d.tname.ipath)) (List.rev (unwrap_def ~look d.tdef [])) @ gadt))
          ds
    | TModule { body; _ } | TFunctor { body; _ } -> List.iter top body
    (* the two arms below: a property's binds and body, which Ui_roots.bodies_of walks too, and a named
       sig's written types *)
    | TProperty p -> report (List.concat_map (fun (_, b) -> body_syms b) p.binds @ body_syms p.body)
    | TSig { items; site = sloc, spath; _ } ->
        report
          (List.concat_map
             (function
               | SigVal (_, _, { wty; wsite = loc, path; _ }) ->
                   let loc, path = if path = [] then (sloc, spath) else (loc, path) in
                   List.map (fun s -> (s, loc, path)) (asyms wty)
               | SigType (_, _, Some d, _, _) -> List.map (fun s -> (s, sloc, spath)) (List.rev (unwrap_def ~look d []))
               | _ -> [])
             items)
    | _ -> ()
  in
  List.iter (top ~toplevel:true) f.tops;
  (* the expression annotations (: e T) as written: per top-level source item, a message its item
     already reported is not repeated *)
  let head p = match p with i :: _ -> Some i | [] -> None in
  let annots =
    List.filter_map
      (fun ((loc, path), t) -> if derived path then None else Some (List.map (fun s -> (s, loc, path)) (asyms t)))
      (f.annots @ List.map (fun (loc, path, t) -> ((loc, path), t)) (core_written core))
    |> List.concat
  in
  let heads = List.sort_uniq compare (List.map (fun (_, _, p) -> head p) annots) in
  List.iter
    (fun h ->
      let had = List.filter_map (fun (d : Diag.t) -> if head d.primary.path = h then Some d.message else None) !acc in
      report (List.filter (fun (m, _, p) -> head p = h && not (List.mem m had)) annots))
    heads;
  (* a user .nli's written types, at its (import ..) form; only qualified prelude names resolve
     (the .nli's own bare names are its own types) *)
  let nli_look mp n = if mp <> [] && Hashtbl.mem ptys (mp, n) then ty_msg ~target mp n else None in
  List.iter
    (fun (i : import) ->
      let loc, path = i.isite in
      report
        (List.concat_map
           (fun it -> List.concat_map (fun t -> List.map (fun s -> (s, loc, path)) (List.rev (ast_syms ~look:nli_look t []))) (nli_item_tys it))
           i.iitems))
    f.imports;
  if target = Target.Melange then ints ~core f |> List.iter (fun d -> if not (derived d.Diag.primary.path) then acc := d :: !acc);
  Diag.sort !acc

(* the derivers whose generated code needs a runtime melange does not have *)
let melange_derivers = [ "yojson"; "sexp"; "gen"; "sql-params"; "sql-row"; "sql-conflict" ]

let derivers ~target ~span_of (steps : Expand.step list) =
  match target with
  | Target.Ocaml -> []
  | Target.Melange ->
      let seen = Hashtbl.create 8 in
      List.filter_map
        (fun (st : Expand.step) ->
          let pre = "derive/" in
          if not (String.starts_with ~prefix:pre st.macro) then None
          else
            let d = String.sub st.macro (String.length pre) (String.length st.macro - String.length pre) in
            if (not (List.mem d melange_derivers)) || Hashtbl.mem seen (st.path, d) then None
            else (
              Hashtbl.replace seen (st.path, d) ();
              let span = Option.value (span_of st.path) ~default:Loc.dummy in
              Some (Diag.make ~code:"emit/target-unsupported" ~span ~path:st.path (deriver_message d))))
        steps
      |> Diag.sort

let requires ~target (f : file) =
  List.filter_map
    (fun n ->
      match Lib_table.find n with
      | Some { only = Some t; _ } when t <> target ->
          let span, path = Option.value (List.assoc_opt n f.require_sites) ~default:(Loc.dummy, []) in
          Some (Diag.make ~code:"emit/target-unsupported" ~span ~path (require_message ~target n))
      | _ -> None)
    f.requires
