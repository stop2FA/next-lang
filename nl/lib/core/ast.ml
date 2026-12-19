(* Core AST: the program after macro expansion, parsed from sexps by Core_parse.
   Every node carries its source span and its positional path (Sexp.path). *)

type ident = { name : string; mark : int option; loc : Loc.span; ipath : int list }  (* ipath: the atom's source path *)

type ty =
  | TName of string list * string * ty list
  | TVar of string
  | TTuple of ty list
  | TArrow of (string option * ty) list * ty
  | TRefine of string * ty * Sexp.t
  | TResult of ty * errrow
  | TSendable of ty

and errrow = RowType of ty | Row of (string * ty list) list

type lit = LInt of int | LFloat of string | LString of string | LChar of char | LBool of bool | LUnit

type pat =
  | PWild
  | PVar of ident
  | PLit of lit
  | PCtor of string list * string * pat list
  | PList of pat list
  | PCons of pat * pat
  | PTuple of pat list
  | PRecord of (string * ident) list  (* label as written ([M.f] allowed), binder: its field name *)
  | PAs of pat * ident
  | POr of pat list
  | PAnnot of pat * ty

(* a call-site label: [~x:e] / [~x], [?x:e] / [?x] *)
type alabel = ALabelled of string | AOptional of string

type expr = { e : expr_desc; loc : Loc.span; path : int list }

(* a lambda/letrec/fn parameter's label: [~x], [?x], [?x : T = atom] (fn only) *)
and plabel = PNone | PLabelled of string | POptional of string * expr option

and expr_desc =
  | ELit of lit
  | EVar of string list * ident
  | ECtor of string list * string * expr list
  | EApp of expr * expr list
  | ELabel of alabel * expr  (* only directly inside [EApp] arguments *)
  | EList of expr list
  | ETuple of expr list
  | ERecord of (ident * expr) list
  | EUpdate of expr * (ident * expr) list
  | EField of expr * ident
  | ELambda of (ident * ty option) list * plabel list * expr
  | ELet of (pat * expr) list * expr
  | ELetQ of (pat * expr) list * expr
  | ELetrec of (ident * (ident * ty option) list * plabel list * expr) list * expr
  | EIf of expr * expr * expr
  | EMatch of expr * clause list
  | EDo of expr list
  | EAnnot of expr * ty
  | ESet of expr * expr
  | EDeref of expr
  | ERef of expr
  | ETodo of string
  | EUnreachable
  | EAssert of Sexp.t
  | EAssume of Sexp.t
  | EParallel of expr * (ident * expr) list * expr
  | EUnsafeSendable of expr * string

and clause = { cpat : pat; guard : expr option; body : expr; cloc : Loc.span; cpath : int list }  (* the arm's span and path *)

type attr = Partial of string | Decreases of Sexp.t | Requires of Sexp.t | Ensures of Sexp.t | Budget of int | Lint_allow of string * string  (* (lint-allow NAME "reason") *)
  | Lemma  (* the fn is a (lemma ..) form (06 §5): result unit, checked like a fn, callable only as a statement, erased *)
  | Affine of string list  (* (affine a b): the type variables a once type may instantiate *)
  | Borrow of string list  (* (borrow x y): the parameters a call does not consume *)

type field = { fname : ident; fty : ty; fmutable : bool; fattrs : Sexp.t list }

(* a GADT constructor (03 §4.4): (Ctor (params) result); gpath, gloc are its form's path and span *)
type gctor = { gname : ident; gargs : (ident * ty) list; gresult : ty; gloc : Loc.span; gpath : int list }

(* A variant's constructors and their argument types; the second list holds, for each constructor
   whose only payload is an inline record, its fields in order: such a constructor's argument types
   are its fields' types, in that order (the payload is read as a tuple of its fields by every pass
   but typing of the record forms and emission). *)
type tydef = Variant of (string * ty list) list * (string * field list) list | Record of field list | Alias of ty | Gadt of gctor list

type tydecl = { tname : ident; tparams : string list; tdef : tydef; derive : string list; tallow : (string * string) list; tonce : bool }
(* [tonce]: the bare [once] atom after the head: an affine type *)

(* a sig type item's trailing atoms: [sendable] (07 §2.3), [private] (02 §3.1: a variant or record
   whose values only its module builds; the .mli prints [type t = private ..]) *)
type tyattrs = { tsendable : bool; tprivate : bool; sonce : bool (* (type t once ..) *) }

type sigitem =
  | SType of ident * string list * tydef option * tyattrs
  | SVal of ident * ty * (string * string) list * attr list
      (* the (lint-allow ..) attributes; the (affine ..) / (borrow ..) attributes *)
  | SMacro of ident
  | SMeasure of ident * (ident * ty) list * ty  (* (measure m ((x : T)) : S), bodiless: 06 §7.5 *)
  | SInvariant of ident * ty * expr  (* (invariant ((x : T)) p) *)
  | SLemma of ident * ty  (* (lemma name ((x : T) ..) (requires p)* (ensures q)+), bodiless (06 §5): its type is the dependent arrow with the requires on the last parameter and the ensures on the unit result *)

type top = { t : top_desc; loc : Loc.span; path : int list }

and top_desc =
  | Fn of { name : ident; params : (ident * ty) list; labels : plabel list; ret : ty; ret_loc : Loc.span; attrs : attr list; body : expr }
      (* labels: aligned with [params]; [PLabelled x] for [(~x : T)], [POptional (x, default)] for
         [(?x : T)] / [(?x : T = atom)] (the parameter's own name is [x]); [PNone] for a positional one,
         including the anonymous unit parameter [()] (ident name "()", type unit, never bound) *)
  | Val of { name : ident; ty : ty; body : expr; vallow : (string * string) list; vunchecked : (string * string) list }
      (* vunchecked: the (sql-unchecked KIND "reason") attributes: (KIND, reason) *)
  | Type of tydecl list
  | Module of { name : ident; sg : sigitem list option; body : top list }
  | ModuleApp of { name : ident; functor_ : string list * string; arg : string list * string }
  | Functor of { name : ident; params : (ident * sigexpr) list; sg : sigitem list option; body : top list }
  | Sig of { name : ident; items : sigitem list }
  | Open of string list
  | Require of string list
  | Import of string list * string option
  | Test of string * expr
  | Example of expr
      (* (example EXPR): typed exactly as a test, lowered to one named [example Mod:L:C]; kept apart
         so nl scope counts it from this tree *)
  | TestIo of string * expr
  | Property of string * (ident * expr) list * expr
  | Measure of { name : ident; params : (ident * ty) list; ret : ty; ret_loc : Loc.span; body : expr }
      (* (measure m ((x : T)) : S body), 06 §3: a function of its parameters; the checker wants exactly one *)
  | Pred of { name : ident; params : (ident * ty) list; body : expr }  (* 06 §2.4 *)
  | Qualifier of { name : ident; params : (ident * ty) list; body : expr }  (* 06 §2.4 *)
  | Invariant of { binder : ident * ty; body : expr }  (* (invariant ((x : T)) p), 06 §7.5 *)

and sigexpr = SigName of string list * string | SigInline of sigitem list

(* a record label as written, [M.f] or [A.B.f], to its module path and its field name;
   an unqualified label is ([], f) *)
let split_label (l : string) =
  match List.rev (String.split_on_char '.' l) with
  | f :: (_ :: _ as rev_mods) when f <> "" && List.for_all (fun m -> m <> "" && Char.uppercase_ascii m.[0] = m.[0] && Char.lowercase_ascii m.[0] <> m.[0]) rev_mods ->
      (List.rev rev_mods, f)
  | _ -> ([], l)

let rec pat_idents = function
  | PWild | PLit _ -> []
  | PVar i -> [ i ]
  | PCtor (_, _, ps) | PList ps | PTuple ps | POr ps -> List.concat_map pat_idents ps
  | PCons (a, b) -> pat_idents a @ pat_idents b
  | PRecord is -> List.map snd is
  | PAs (p, i) -> pat_idents p @ [ i ]
  | PAnnot (p, _) -> pat_idents p

let rec expr_binders (e : expr) : ident list =
  let go = expr_binders in
  match e.e with
  | ELit _ | EVar _ | ETodo _ | EUnreachable | EAssert _ | EAssume _ -> []
  | ECtor (_, _, xs) | EList xs | ETuple xs | EDo xs -> List.concat_map go xs
  | EApp (x, xs) -> List.concat_map go (x :: xs)
  | ELabel (_, x) -> go x
  | ERecord fs -> List.concat_map (fun (_, x) -> go x) fs
  | EUpdate (x, fs) -> go x @ List.concat_map (fun (_, y) -> go y) fs
  | EField (x, _) | EAnnot (x, _) | EDeref x | ERef x | EUnsafeSendable (x, _) -> go x
  | ESet (a, b) -> go a @ go b
  | ELambda (ps, _, b) -> List.map fst ps @ go b
  | ELet (bs, b) | ELetQ (bs, b) -> List.concat_map (fun (p, x) -> pat_idents p @ go x) bs @ go b
  | ELetrec (fs, b) -> List.concat_map (fun (n, ps, _, x) -> (n :: List.map fst ps) @ go x) fs @ go b
  | EIf (a, b, c) -> go a @ go b @ go c
  | EMatch (s, cls) ->
      go s @ List.concat_map (fun cl -> pat_idents cl.cpat @ Option.fold ~none:[] ~some:go cl.guard @ go cl.body) cls
  | EParallel (a, bs, b) -> go a @ List.concat_map (fun (i, x) -> i :: go x) bs @ go b

(* Every local binder ident of [tops] (fn, lambda and letrec parameters, let/let?/letrec names,
   pattern variables, property variables), for diagnostics that point at a binder (Emit). *)
let rec binders (tops : top list) : ident list =
  List.concat_map
    (fun t ->
      match t.t with
      | Fn { params; body; _ } -> List.map fst params @ expr_binders body
      | Val { body; _ } | Test (_, body) | TestIo (_, body) | Example body -> expr_binders body
      | Property (_, bs, body) -> List.concat_map (fun (i, x) -> i :: expr_binders x) bs @ expr_binders body
      | Module { body; _ } | Functor { body; _ } -> binders body
      | Measure { params; body; _ } -> List.map fst params @ expr_binders body
      | Type _ | ModuleApp _ | Sig _ | Open _ | Require _ | Import _ -> []
      | Pred _ | Qualifier _ | Invariant _ -> [] (* logic only: emit nothing *))
    tops

(* the (example ..) forms of [tops], module and functor bodies included *)
let rec example_count (tops : top list) =
  List.fold_left
    (fun n t ->
      match t.t with
      | Example _ -> n + 1
      | Module { body; _ } | Functor { body; _ } -> n + example_count body
      | _ -> n)
    0 tops

(* The fn-shaped view of a top: a [Fn] or a [Measure], which is a function of its parameters
   (checked, ordered and emitted as one). *)
let fn_view (t : top) =
  match t.t with
  | Fn { name; params; ret; ret_loc; attrs; body; _ } -> Some (name, params, ret, ret_loc, attrs, body)
  | Measure { name; params; ret; ret_loc; body } -> Some (name, params, ret, ret_loc, [], body)
  | _ -> None

(* Qualified names (module path @ [name]) declared as measures anywhere in [tops], module and
   functor bodies included. *)
let rec measure_names ?(mp = []) (tops : top list) : string list list =
  List.concat_map
    (fun t ->
      match t.t with
      | Measure { name; _ } -> [ mp @ [ name.name ] ]
      | Module { name; body; _ } | Functor { name; body; _ } -> measure_names ~mp:(mp @ [ name.name ]) body
      | _ -> [])
    tops

(* A written arrow argument's label: the one place that decodes the name as written, [Some "~x"] is
   [Labelled "x"], [Some "?x"] is [Optional "x"], a plain name or none is [Nolabel]. *)
let lbl_of_name (n : string option) : Ty.lbl =
  match n with
  | Some x when String.length x > 1 && x.[0] = '~' -> Labelled (String.sub x 1 (String.length x - 1))
  | Some x when String.length x > 1 && x.[0] = '?' -> Optional (String.sub x 1 (String.length x - 1))
  | _ -> Nolabel

(* A written arrow argument's name with its label mark dropped: [(~x : T)] and [(?x : T)]
   (02 §3.2) name [x] for later refinements, as [(x : T)] does. *)
let arg_name (n : string option) =
  match lbl_of_name n with Labelled x | Optional x -> Some x | Nolabel -> n

(* The labels of a written type's outermost arrow, one per argument ([Some x] for [(~x : T)]);
   [] for a type that is not an arrow. *)
let arrow_labels (t : ty) =
  match t with
  | TArrow (args, _) -> List.map (fun (n, _) -> match lbl_of_name n with Labelled x -> Some x | _ -> None) args
  | _ -> []

(* Written types and type definitions in 02 syntax, one line (nl sig, nl audit). *)
let rec ty_text (t : ty) =
  let app h args = if args = [] then h else "(" ^ String.concat " " (h :: args) ^ ")" in
  match t with
  | TName (mods, n, args) -> app (String.concat "." (mods @ [ n ])) (List.map ty_text args)
  | TVar v -> v
  | TTuple ts -> app "tuple" (List.map ty_text ts)
  | TArrow (args, r) ->
      app "->" (List.map (function Some n, t -> "(" ^ n ^ " : " ^ ty_text t ^ ")" | None, t -> ty_text t) args @ [ ty_text r ])
  | TRefine (v, t, p) -> "{" ^ v ^ " : " ^ ty_text t ^ " | " ^ Sexp.to_string p ^ "}"
  | TResult (t, RowType e) -> app "result" [ ty_text t; ty_text e ]
  | TResult (t, Row tags) -> app "result" [ ty_text t; app "|" (List.map (fun (c, ts) -> app c (List.map ty_text ts)) tags) ]
  | TSendable t -> app "sendable" [ ty_text t ]

let tydef_text (d : tydef) =
  let app h args = "(" ^ String.concat " " (h :: args) ^ ")" in
  let record fs =
    app "record" (List.map (fun (f : field) -> "(" ^ (if f.fmutable then "mutable " else "") ^ f.fname.name ^ " : " ^ ty_text f.fty ^ ")") fs)
  in
  match d with
  | Variant (cs, inl) ->
      app "|"
        (List.map
           (fun (c, ts) ->
             match List.assoc_opt c inl with
             | Some fs -> app c [ record fs ]
             | None -> if ts = [] then c else app c (List.map ty_text ts))
           cs)
  | Record fs -> record fs
  | Alias t -> ty_text t
  | Gadt gs ->
      app "gadt"
        (List.map
           (fun g ->
             app g.gname.name
               [ "(" ^ String.concat " " (List.map (fun ((i : ident), t) -> "(" ^ i.name ^ " : " ^ ty_text t ^ ")") g.gargs) ^ ")"; ty_text g.gresult ])
           gs)
