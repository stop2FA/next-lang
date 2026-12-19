(* lint/consume-once: a binder of a tracked typestate type that is not once, passed to a transition and
   used again on some path. One flow walk per root, in evaluation order, with the once pass's path
   discipline (states, joins, a lexical scope of binder uids); it duplicates that discipline rather than
   sharing once.ml. See consume_lint.mli. Depends on Tast, Ty, Env, Nli, Diag (and the UTF-8-safe clip of
   Sql_lint_text); never on Lint, which calls it. *)

open Tast

type site = Loc.span * int list

(* a consumption: where, by which callee (as spelled), of which type (its path and written head);
   [param]: how the callee's consuming parameter is named for the hint's (borrow ..) advice *)
type param = Named of string  (* a same-file fn's written parameter *)
           | Sealed of string  (* a same-file fn's written parameter, the fn exported through a sig: its sig val needs the same (borrow ..) *)
           | Nli_named of string  (* a user .nli val's written parameter: its (borrow ..) needs an (audit ..) *)
           | Unnamed of int  (* a user .nli val's parameter written without a name, by 1-based position *)

type cons = { at : site; callee : string; head : string; tpath : Ty.path; param : param }

(* a binder's state on one path; [Maybe c]: consumed at [c] on some path of a join, not on another *)
type state = Live | Consumed of cons | Maybe of cons

module IM = Map.Make (Int)

(* [None]: an unreachable path (todo, unreachable) *)
type states = state IM.t option

type binder = { uid : int; name : string }

let clip = Sql_lint_text.clip
let site_of (e : expr) : site = (e.loc, e.path)

(* a local's nl spelling without its hygiene mark *)
let base ml = fst (Mlname.split_mark ml)

(* ---------- per-file facts: tracked types, state atoms ---------- *)

type kind =
  | Local of typedef
  | Import of string list * Nli.attr list * Ast.tydef option  (* parameter names, attributes, definition *)

type info = {
  file : file;
  kinds : (Ty.path, kind) Hashtbl.t;
  atoms : (Ty.path, unit) Hashtbl.t;  (* user-declared arity-0 types *)
  once : Ty.path -> bool;
  params : (Ty.path, int list) Hashtbl.t;  (* the state parameters of a type path ([] not tracked), cached *)
  heads : (Ty.path, string list) Hashtbl.t;  (* the written parameter names of a same-file or imported type *)
  any : bool;  (* some type of the file or its imports is tracked: otherwise the walk is skipped *)
  uvals : (site, Env.value_info) Hashtbl.t;  (* Tast.file.uvals by occurrence site *)
}

let split_item modpath name =
  match List.rev (String.split_on_char '.' name) with last :: pre -> (modpath @ List.rev pre, last) | [] -> (modpath, name)

let rec occurs id t =
  match Ty.repr t with
  | Ty.TVar { contents = Unbound (i, _) } -> i = id
  | TVar _ -> false
  | TCon (_, ts) | TTuple ts -> List.exists (occurs id) ts
  | TArrow (_, a, b) -> occurs id a || occurs id b
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> occurs id p | None -> false) (Ty.view_row r).tags

(* [id], the type's [k]th parameter, used outside its own position of the type's
   self-application [self]: (With (req s) string) threads [s] through [(req s)] and does not use it;
   any other occurrence, a different position of a self-application included, is a use *)
let rec used_in ~self ~k id t =
  match Ty.repr t with
  | Ty.TCon (p, ts) when p = self ->
      List.exists Fun.id
        (List.mapi
           (fun j a -> match Ty.repr a with Ty.TVar { contents = Unbound (i, _) } when j = k && i = id -> false | _ -> used_in ~self ~k id a)
           ts)
  | Ty.TCon (_, ts) | TTuple ts -> List.exists (used_in ~self ~k id) ts
  | TArrow (_, a, b) -> used_in ~self ~k id a || used_in ~self ~k id b
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> used_in ~self ~k id p | None -> false) (Ty.view_row r).tags
  | _ -> occurs id t

(* [n], the [k]th parameter of the .nli type [self], used in a written type: as [used_in] *)
let rec occurs_w ~self ~k n (t : Ast.ty) =
  let go = occurs_w ~self ~k n in
  match t with
  | TVar m -> m = n
  | TName ([], h, ts) when h = self -> List.exists Fun.id (List.mapi (fun j a -> match a with Ast.TVar m when j = k && m = n -> false | _ -> go a) ts)
  | TName (_, _, ts) | TTuple ts -> List.exists go ts
  | TArrow (ps, r) -> List.exists (fun (_, t) -> go t) ps || go r
  | TRefine (_, b, _) | TSendable b -> go b
  | TResult (t, RowType e) -> go t || go e
  | TResult (t, Row tags) -> go t || List.exists (fun (_, ts) -> List.exists go ts) tags

let indices l = List.mapi (fun i _ -> i) l

(* a user-declared arity-0 type, never a locally abstract constant *)
let is_atom info t = match Ty.repr t with Ty.TCon (p, []) -> (not (Ty.is_abstract p)) && Hashtbl.mem info.atoms p | _ -> false

(* a type variable or a locally abstract constant: a state argument a signature leaves open *)
let is_var t = match Ty.repr t with Ty.TVar _ -> true | TCon (p, []) -> Ty.is_abstract p | _ -> false

(* the state parameters of [p]: phantom by non-use (record, variant), atom-indexed in every
   constructor result (GADT), every parameter of an unshimmed .nli opaque type, a shim's (phantom ..)
   names; never a once type, a prelude type or a functor parameter's *)
let compute_params info (p : Ty.path) : int list =
  if info.once p then []
  else
    match Hashtbl.find_opt info.kinds p with
    | None -> []
    | Some (Local td) -> (
        let unused ts =
          List.concat (List.mapi (fun k id -> if List.exists (used_in ~self:td.dpath ~k id) ts then [] else [ id ]) td.dparams)
        in
        let pos ids = List.concat (List.mapi (fun i id -> if List.mem id ids then [ i ] else []) td.dparams) in
        match td.ddef with
        | `Record fs -> pos (unused (List.map (fun (_, t, _) -> t) fs))
        | `Variant cs -> pos (unused (List.concat_map snd cs))
        | `Gadt [] -> []
        | `Gadt cs ->
            List.filter
              (fun k ->
                List.for_all
                  (fun (_, _, _, r) ->
                    match Ty.repr r with Ty.TCon (_, args) when List.length args > k -> is_atom info (List.nth args k) | _ -> false)
                  cs)
              (indices td.dparams)
        | `Alias _ | `Abstract -> [])
    | Some (Import (ps, attrs, def)) -> (
        if List.mem Nli.Once attrs then []
        else
          let shim = List.exists (function Nli.Shim _ -> true | _ -> false) attrs in
          let phantom = List.concat_map (function Nli.Phantom ns -> ns | _ -> []) attrs in
          let named ns = List.concat (List.mapi (fun i n -> if List.mem n ns then [ i ] else []) ps) in
          match def with
          | None -> if shim then named phantom else indices ps
          | Some (Ast.Record fs) ->
              named (List.concat (List.mapi (fun k n -> if List.exists (fun (fl : Ast.field) -> occurs_w ~self:p.name ~k n fl.fty) fs then [] else [ n ]) ps))
          | Some (Ast.Variant (cs, _)) ->
              named (List.concat (List.mapi (fun k n -> if List.exists (fun (_, ts) -> List.exists (occurs_w ~self:p.name ~k n) ts) cs then [] else [ n ]) ps))
          | Some (Ast.Alias _ | Ast.Gadt _) -> [])

(* [build] fills [params] for every path of [kinds], classifying each one without short-circuit;
   any other path has no state parameters and is not cached, so [params] is read-only once
   [build] returns *)
let state_params info p =
  match Hashtbl.find_opt info.params p with
  | Some ks -> ks
  | None ->
      if not (Hashtbl.mem info.kinds p) then []
      else
        let ks = compute_params info p in
        Hashtbl.replace info.params p ks;
        ks

let build (f : file) : info =
  let kinds = Hashtbl.create 16 and atoms = Hashtbl.create 16 and heads = Hashtbl.create 16 in
  List.iter
    (fun (td : typedef) ->
      Hashtbl.replace kinds td.dpath (Local td);
      match td.ddef with `Alias _ -> () | _ -> if td.dparams = [] then Hashtbl.replace atoms td.dpath ())
    f.typedefs;
  List.iter
    (fun (i : import) ->
      let mp = String.split_on_char '.' i.imodule in
      List.iter
        (function
          | Nli.NType { name; params; def; attrs; _ } ->
              let m, n = split_item mp name in
              let p = { Ty.modpath = m; name = n } in
              if not (Hashtbl.mem kinds p) then Hashtbl.replace kinds p (Import (params, attrs, def));
              Hashtbl.replace heads p params;
              (match def with Some (Ast.Alias _) -> () | _ -> if params = [] then Hashtbl.replace atoms p ())
          | NVal _ -> ())
        i.iitems)
    f.imports;
  let rec tydecls mp ts =
    List.iter
      (function
        | TType ds -> List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace heads { Ty.modpath = mp; name = d.tname.name } d.tparams) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> tydecls (mp @ [ name ]) body
        | _ -> ())
      ts
  in
  tydecls [] f.tops;
  let pre = Env.prelude_once () in
  let once p = List.mem p f.once_types || List.mem p pre in
  let uvals = Hashtbl.create 16 in
  List.iter (fun (k, v) -> Hashtbl.replace uvals k v) f.uvals;
  let info = { file = f; kinds; atoms; once; params = Hashtbl.create 16; heads; any = false; uvals } in
  (* every path of [kinds] is classified (no short-circuit), so [params] is complete
     before [info] is published *)
  let any =
    Hashtbl.fold
      (fun p _ acc ->
        let ks = state_params info p in
        acc || ks <> [])
      kinds false
  in
  { info with any }

(* one analysis per file (physical identity), as [Lint.last]: the pair is swapped in one write, and
   its [info] is complete when published and not written after [build] (see [state_params]) *)
let last : (file * info) option ref = ref None

let info_of f =
  match !last with
  | Some (g, i) when g == f -> i
  | _ ->
      let i = build f in
      last := Some (f, i);
      i

(* the written head of [p]: its name and parameters as declared, else the bare name *)
let head info (p : Ty.path) =
  match Hashtbl.find_opt info.heads p with
  | Some [] | None -> p.name
  | Some ps -> "(" ^ String.concat " " (p.name :: ps) ^ ")"

(* the same-file type declaration's allows: the type-level escape *)
let type_allows info (p : Ty.path) =
  let f = info.file in
  let strip = function m :: r when m = f.module_name -> r | l -> l in
  let want = p.modpath @ [ p.name ] in
  List.filter_map
    (fun (d : lint_decl) -> if d.lkind = "type" && (d.lname = want || strip d.lname = strip want) then Some (d.lpath, d.lallow) else None)
    f.lint_decls

(* ---------- transitions ---------- *)

(* the occurrences of [t] in a result: itself, an [option]/[result] Ok payload, an [Outcome.t] Done
   payload, a tuple component *)
let rec mentions t (r : Ty.t) =
  match Ty.repr r with
  | Ty.TCon (p, args) when p = t -> [ args ]
  | TCon ({ modpath = []; name = "result" | "option" }, a :: _) -> mentions t a
  | TCon ({ modpath = [ "Outcome" ]; name = "t" }, a :: _) -> mentions t a
  | TTuple ts -> List.concat_map (mentions t) ts
  | _ -> []

(* the parameter positions of the arrow [params -> ret] that are transitions, with their type path *)
let classify info (params : Ty.t list) (ret : Ty.t) : (int * Ty.path) list =
  List.concat
    (List.mapi
       (fun i pt ->
         match Ty.repr pt with
         | Ty.TCon (t, args) -> (
             match state_params info t with
             | [] -> []
             | ks ->
                 let st args = List.filter_map (fun k -> List.nth_opt args k) ks in
                 let open_or_atom a = is_atom info a || is_var a in
                 let sa = st args in
                 if List.length sa <> List.length ks || not (List.for_all open_or_atom sa) then []
                 else if
                   List.exists
                     (fun bargs ->
                       let sb = st bargs in
                       List.length sb = List.length ks
                       && List.for_all open_or_atom sb
                       && (List.exists (is_atom info) sa || List.exists (is_atom info) sb))
                     (mentions t ret)
                 then [ (i, t) ]
                 else [])
         | _ -> [])
       params)

(* the first [n] components of an arrow and its result *)
let split_arrow n t =
  let rec go n acc t =
    if n = 0 then Some (List.rev acc, t)
    else match Ty.repr t with Ty.TArrow (_, a, r) -> go (n - 1) (a :: acc) r | _ -> None
  in
  go n [] t

let strip_label n = if String.length n > 1 && (n.[0] = '~' || n.[0] = '?') then String.sub n 1 (String.length n - 1) else n

(* the positions of [vi]'s borrowed parameters, by its written arrow (Once.borrowed_positions) *)
let borrowed_positions (vi : Env.value_info) =
  match Env.borrow vi with
  | [] -> []
  | bs ->
      let rec params (t : Ast.ty) = match t with TArrow (ps, _) -> ps | TRefine (_, b, _) | TSendable b -> params b | _ -> [] in
      let ps = match vi.wty with Some w -> params w | None -> [] in
      let bs = List.map strip_label bs in
      List.concat (List.mapi (fun i (n, _) -> match n with Some n when List.mem (strip_label n) bs -> [ i ] | _ -> []) ps)

let written_arity (vi : Env.value_info) =
  let rec params (t : Ast.ty) = match t with TArrow (ps, _) -> Some (List.length ps) | TRefine (_, b, _) | TSendable b -> params b | _ -> None in
  Option.bind vi.wty params

let rec arity t = match Ty.repr t with Ty.TArrow (_, _, r) -> 1 + arity r | _ -> 0

(* the written parameter names of a .nli val's arrow, [None] where a parameter has no name *)
let written_names (vi : Env.value_info) =
  let rec params (t : Ast.ty) = match t with TArrow (ps, _) -> List.map fst ps | TRefine (_, b, _) | TSendable b -> params b | _ -> [] in
  match vi.wty with Some w -> params w | None -> []

(* the same-file value at [p] (module prefix stripped) is exported through a sig
   (its enclosing module's, or the file's for a top-level value): Modules.match_sig requires the sig
   val's (borrow ..) to equal the definition's *)
let sig_exported (f : file) (p : string list) =
  let has items n = List.exists (function SigVal (m, _, _) -> m = n | _ -> false) items in
  let rec go sg tops = function
    | [ n ] -> ( match sg with Some items -> has items n | None -> false)
    | m :: rest ->
        List.exists
          (function
            | TModule { name; sg; body; _ } | TFunctor { name; sg; body; _ } -> name = m && go sg body rest
            | _ -> false)
          tops
    | [] -> false
  in
  go f.file_sig f.tops p

(* the callee's consuming positions (transition positions not borrowed, with the type and how the
   parameter is named) and its spelled name, when the application is saturated; a
   prelude value is never a transition *)
let callee ctx_info ~sig_of (f : expr) (nargs : int) : ((int * Ty.path * param) list * string) option =
  let found body n borrowed pname name =
    if nargs < n then None
    else
      match split_arrow n body with
      | None -> None
      | Some (ps, r) -> (
          match List.filter (fun (i, _) -> not (List.mem i borrowed)) (classify ctx_info ps r) with
          | [] -> None
          | cs -> Some (List.map (fun (i, t) -> (i, t, pname i)) cs, name))
  in
  match f.e with
  | Var { def = Some p; _ } -> (
      match sig_of p with
      | Some (fn : fn) ->
          (* the file's own module path drops only where [sig_of] (as [Lint.top_lookup]) reached the
             fn through it: a local module named like the file keeps its name ([A.f]) *)
          let strip = function
            | m :: (_ :: _ as r) when m = ctx_info.file.module_name && (match sig_of r with Some g -> g == fn | None -> false) -> r
            | l -> l
          in
          let bs = List.concat_map (function Ast.Borrow ns -> List.map strip_label ns | _ -> []) fn.attrs in
          let own = List.concat (List.mapi (fun i (n, _) -> if List.mem (strip_label (base n)) bs then [ i ] else []) fn.params) in
          let site = match Hashtbl.find_opt ctx_info.uvals (site_of f) with Some vi -> borrowed_positions vi | None -> [] in
          let sealed = sig_exported ctx_info.file (strip p) in
          let pname i =
            match List.nth_opt fn.params i with
            | Some (n, _) -> if sealed then Sealed (strip_label (base n)) else Named (strip_label (base n))
            | None -> Unnamed (i + 1)
          in
          found fn.scheme.body (List.length fn.params) (own @ site) pname (String.concat "." (strip p))
      | None -> None)
  | Var { nli = Some ({ origin = `Import _; _ } as vi); path; ml; _ } ->
      let n = match written_arity vi with Some n -> n | None -> arity vi.scheme.body in
      let name = if vi.vpath <> [] then String.concat "." vi.vpath else String.concat "." (path @ [ ml ]) in
      let names = written_names vi in
      let pname i = match List.nth_opt names i with Some (Some n) -> Nli_named (strip_label n) | _ -> Unnamed (i + 1) in
      found vi.scheme.body n (borrowed_positions vi) pname name
  | _ -> None

(* ---------- the walk ---------- *)

let rec pat_vars = function
  | PVar n -> [ n ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps -> List.concat_map pat_vars ps
  | POr (p :: _) -> pat_vars p
  | POr [] -> []
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, n) -> pat_vars p @ [ n ]
  | PWild | PLit _ -> []

let join (branches : states list) : states =
  match List.filter_map Fun.id branches with
  | [] -> None
  | ms ->
      let keys = List.sort_uniq compare (List.concat_map (fun m -> List.map fst (IM.bindings m)) ms) in
      let one uid =
        let sts = List.map (fun m -> Option.value (IM.find_opt uid m) ~default:Live) ms in
        match List.find_map (function Maybe c -> Some c | _ -> None) sts with
        | Some c -> Some (Maybe c)
        | None -> (
            match List.find_map (function Consumed c -> Some c | _ -> None) sts with
            | None -> None
            | Some c -> if List.mem Live sts then Some (Maybe c) else Some (Consumed c))
      in
      Some (List.fold_left (fun acc uid -> match one uid with Some st -> IM.add uid st acc | None -> acc) IM.empty keys)

let message ~binder ~callee ~head =
  Printf.sprintf "`%s` is used after `%s` moved it to a new state; declare `(type %s once …)` to make reuse an error" (clip 20 binder)
    (clip 20 callee) (clip 20 head)

(* (borrow ..) names the callee's own parameter at the consuming position *)
let hint_text ~carrier ~param ~callee =
  let callee = clip 20 callee in
  let borrow =
    match param with
    | Named p -> Printf.sprintf "add (borrow %s) to `%s`" (clip 20 p) callee
    | Sealed p -> Printf.sprintf "add (borrow %s) to `%s` and to its sig val (name the parameter there)" (clip 20 p) callee
    | Nli_named p -> Printf.sprintf "add (borrow %s) (audit \"…\") to `%s`" (clip 20 p) callee
    | Unnamed k -> Printf.sprintf "name parameter %d of `%s` and add (borrow <name>) (audit \"…\")" k callee
  in
  Printf.sprintf "declare the type once, %s, or (lint-allow consume-once \"reason\") %son the type" borrow
    (match carrier with [] -> "" | c -> Printf.sprintf "on `%s` or " (clip 40 (String.concat "." c)))

let tracks f = (info_of f).any

let check (f : file) ?(carrier = []) ~(sig_of : string list -> fn option)
    ~(report : also:(int list * (string * string) list) list -> node:expr -> (unit -> Diag.t) -> bool) (root : expr) : unit =
  let info = info_of f in
  if info.any then begin
    let counter = ref 0 in
    let fresh name =
      incr counter;
      { uid = !counter; name = base name }
    in
    let implicit = Hashtbl.create 8 in
    let fired = Hashtbl.create 8 in
    let lookup scope ml =
      match List.assoc_opt ml scope with
      | Some b -> b
      | None -> (
          match Hashtbl.find_opt implicit ml with
          | Some b -> b
          | None ->
              let b = fresh ml in
              Hashtbl.add implicit ml b;
              b)
    in
    let local scope (e : expr) = match e.e with Var { ml; path = []; def = None; nli = None; _ } -> Some (lookup scope ml) | _ -> None in
    (* the binder counts as reported only when [report] took the report (not a macro
       template node), so a stale use in template text does not silence a later real one *)
    let fire b c (e : expr) =
      if not (Hashtbl.mem fired b.uid) then begin
        let took =
          report ~also:(type_allows info c.tpath) ~node:e (fun () ->
              let h = { Diag.title = hint_text ~carrier ~param:c.param ~callee:c.callee; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] } in
              Diag.make ~code:"lint/consume-once" ~span:e.loc ~path:e.path
                ~secondary:[ (fst c.at, snd c.at, "moved to a new state here") ]
                ~fixes:[ h ]
                (message ~binder:b.name ~callee:c.callee ~head:c.head))
        in
        if took then Hashtbl.add fired b.uid ()
      end
    in
    let use (s : states) b e =
      (match s with
      | Some m -> ( match IM.find_opt b.uid m with Some (Consumed c | Maybe c) -> fire b c e | Some Live | None -> ())
      | None -> ());
      s
    in
    let consume (s : states) b e c =
      match s with
      | None -> None
      | Some m -> (
          match IM.find_opt b.uid m with
          | Some (Consumed c' | Maybe c') ->
              fire b c' e;
              s
          | Some Live | None -> Some (IM.add b.uid (Consumed c) m))
    in
    let bind scope names = List.fold_left (fun sc n -> (n, fresh n) :: sc) scope names in
    (* [guard]: inside a match guard, a transition reads (no consumption) *)
    let rec expr scope guard (s : states) (e : expr) : states =
      match s with
      | None -> None
      | Some _ -> (
          match e.e with
          | Lit _ | Omit -> s
          | Todo _ | Unreachable -> None
          | Var _ -> ( match local scope e with Some b -> use s b e | None -> s)
          | App (fn, args) ->
              let s = expr scope guard s fn in
              let cs =
                match callee info ~sig_of fn (List.length args) with
                | Some (cs, name) -> List.map (fun (i, t, param) -> (i, (t, param, name))) cs
                | None -> []
              in
              let args = List.mapi (fun i a -> (i, a, local scope a)) args in
              (* the argument subexpressions first, in order; then this application's bare binders:
                 the consuming positions first, then the others, so a binder both consumed and read by
                 one call fires whatever the argument order *)
              let s = List.fold_left (fun s (_, a, b) -> match b with Some _ -> s | None -> expr scope guard s a) s args in
              let consuming (i, _, _) = (not guard) && List.mem_assoc i cs in
              let firsts, rest = List.partition consuming args in
              List.fold_left
                (fun s (i, (a : expr), b) ->
                  match b with
                  | None -> s
                  | Some b -> (
                      match List.assoc_opt i cs with
                      | Some (t, param, name) when not guard ->
                          consume s b a { at = site_of a; callee = name; head = head info t; tpath = t; param }
                      | _ -> use s b a))
                s (firsts @ rest)
          | List xs | Tuple xs | Do xs -> exprs scope guard s xs
          | Ctor { args; _ } -> exprs scope guard s args
          | Record (fs, _) -> exprs scope guard s (List.map snd fs)
          | Update (r, fs, _) -> exprs scope guard s (r :: List.map snd fs)
          | Field (x, _, _, _) | Coerce (x, _) | Deref x | Ref x | Unsafe (x, _) -> expr scope guard s x
          | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> exprs scope guard s [ a; b ]
          | Lambda (ps, body) ->
              (* walked on a copy of the outer state; what happens inside stays inside *)
              ignore (expr (bind scope (List.map fst ps)) false s body);
              s
          | Let (binds, body) ->
              let scope, s =
                List.fold_left
                  (fun (scope, s) (p, init) ->
                    let s = expr scope guard s init in
                    (bind scope (pat_vars p), s))
                  (scope, s) binds
              in
              expr scope guard s body
          | LetQ { binds; body; _ } ->
              (* the init's consumption holds on both paths; the state after is the body's *)
              let scope, s =
                List.fold_left
                  (fun (scope, s) (p, init, _) ->
                    let s = expr scope guard s init in
                    (bind scope (pat_vars p), s))
                  (scope, s) binds
              in
              expr scope guard s body
          | Letrec (ms, body) ->
              let scope = bind scope (List.map (fun (n, _, _, _) -> n) ms) in
              List.iter (fun (_, ps, _, b) -> ignore (expr (bind scope (List.map fst ps)) false s b)) ms;
              expr scope guard s body
          | If (c, a, b) ->
              let s = expr scope guard s c in
              join [ expr scope guard s a; expr scope guard s b ]
          | Match (x, cls) ->
              let s = expr scope guard s x in
              join
                (List.map
                   (fun (cl : clause) ->
                     let scope = bind scope (pat_vars cl.pat) in
                     (* a guard is a read in its arm's prefix; its state is discarded *)
                     Option.iter (fun g -> ignore (expr scope true s g)) cl.guard;
                     expr scope guard s cl.body)
                   cls)
          | Assert _ | Assume _ -> s
          | RuntimeCheck (_, _, k) -> expr scope guard s k
          | Parallel { pool; binds; body } ->
              let s = expr scope guard s pool in
              let s = exprs scope guard s (List.map snd binds) in
              expr (bind scope (List.map fst binds)) guard s body)
    and exprs scope guard s es = List.fold_left (expr scope guard) s es in
    ignore (expr [] false (Some IM.empty) root)
  end

(* ---------- the per-file summary nl scope reads ---------- *)

type summary = { tracked : Ty.path list; transitions : string list }

(* the root expressions [check] walks for a lint (fn, measure, val, test and property bodies, module
   and functor bodies included; contracts are specification terms and are skipped) *)
let rec summary_roots acc = function
  | TFn fs -> List.fold_left (fun acc (fn : fn) -> fn.body :: acc) acc fs
  | TMeasure fn -> fn.body :: acc
  | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> body :: acc
  | TProperty p -> List.rev_append (List.map snd p.binds @ [ p.body ]) acc
  | TModule { body; _ } | TFunctor { body; _ } -> List.fold_left summary_roots acc body
  | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc

let summary (f : file) : summary =
  let info = info_of f in
  if not info.any then { tracked = []; transitions = [] }
  else
    let tracked = List.sort_uniq compare (Hashtbl.fold (fun p _ acc -> if state_params info p <> [] then p :: acc else acc) info.kinds []) in
    (* the same-file fns by path (module path @ name), modules and functors included *)
    let fns =
      let acc = ref [] in
      let rec go mp ts =
        List.iter
          (function
            | TFn fs -> List.iter (fun (fn : fn) -> acc := (mp @ [ fn.name ], fn) :: !acc) fs
            | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
            | _ -> ())
          ts
      in
      go [] f.tops;
      List.rev !acc
    in
    let sig_of p =
      match List.assoc_opt p fns with
      | Some fn -> Some fn
      | None -> ( match p with m :: r when m = f.module_name -> List.assoc_opt r fns | _ -> None)
    in
    (* by declaration: a same-file fn whose transition positions minus its own (borrow ..) ones are
       non-empty, as [callee] classifies a saturated call of it (no use site, so no site borrows) *)
    let declared =
      List.filter_map
        (fun (p, (fn : fn)) ->
          let v = { e = Var { ml = fn.ml; path = []; pure = false; def = Some p; nli = None; lemma = false }; ty = fn.scheme.body; loc = Loc.dummy; path = [] } in
          Option.map snd (callee info ~sig_of v max_int))
        fns
    in
    (* by use: each user .nli val a root names that [callee] classifies as a transition *)
    let used = ref [] in
    List.iter
      (Infer.iter_expr (fun (e : expr) ->
           match e.e with
           | Var { nli = Some { origin = `Import _; _ }; _ } -> (
               match callee info ~sig_of e max_int with Some (_, name) -> used := name :: !used | None -> ())
           | _ -> ()))
      (List.fold_left summary_roots [] f.tops);
    { tracked; transitions = List.sort_uniq compare (declared @ !used) }
