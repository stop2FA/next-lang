(* Typed AST: the checker's output and the emitter's input (11). Every expression carries its
   inferred type, source span and positional path. Names in [ml] fields are nl spellings
   (Mlname maps them to OCaml); marked locals carry a "__<mark>" suffix. *)

type expr = { e : expr_desc; ty : Ty.t; loc : Loc.span; path : int list }

and expr_desc =
  | Lit of Ast.lit
  | Var of { ml : string; path : string list; pure : bool; def : string list option; nli : Env.value_info option; lemma : bool }
      (* def: the top-level user value it denotes, as Infer resolved it (module path @ name); None for a
         local, a prelude value or an unbound name. The refinement checker reads it, never re-resolves.
         nli: the .nli entry of a prelude or imported value (its written type, attributes and origin; the
         send pass reads it), None for a local, a user top-level value (which [def] names) or an unbound name.
         lemma: the value is a lemma (06 §5): a user (lemma ..), a signature's or a .nli's; its calls are
         statements the emitter drops ({!is_lemma_call}). *)
  | Ctor of { ml : string; path : string list; args : expr list; row_tag : bool; fields : (string * int) list option }
      (* row_tag: emitted as `Tag; fields: an inline record constructor: its
         [args] are the field values in declaration order (the payload read as a tuple of its fields),
         and [fields] lists (field, index in [args]) in the order written, which is the order of
         evaluation and of emission; None for any other constructor *)
  | App of expr * expr list
  | List of expr list
  | Tuple of expr list
  | Record of (string * expr) list * string list  (* the labels' module path ([] unqualified) *)
  | Update of expr * (string * expr) list * string list
  | Field of expr * string * bool * string list  (* mutable?; the label's module path *)
  | Lambda of (string * Ty.t) list * expr
  | Let of (pat * expr) list * expr
  | LetQ of { binds : (pat * expr * Ty.row option) list; body : expr; row : Ty.row }
      (* per-bind coercion target when narrower *)
  | Letrec of (string * (string * Ty.t) list * Ty.lbl list * expr) list * expr  (* name, params, the params' arrow labels (aligned), body *)
  | If of expr * expr * expr
  | Match of expr * clause list
  | Do of expr list
  | Coerce of expr * Ty.row  (* widening, 11 §1.2 *)
  | Set of expr * expr
  | Deref of expr
  | Ref of expr
  | SetField of expr * string * expr * string list
  | Todo of string
  | Unreachable
  | Assert of expr * Sexp.t  (* (assert p) and p as written: proved by the refinement checker (06); under --runtime-checks a RuntimeCheck labelled FILE:L:C: assert p (Instrument) *)
  | Assume of expr  (* (assume p): trusted, never checked; emits nothing *)
  | RuntimeCheck of string * expr * expr  (* label, predicate, continuation: check, then continue *)
  | Div of expr * expr
  | Rem of expr * expr  (* checked division, 09 §2 *)
  | Parallel of { pool : expr; binds : (string * expr) list; body : expr }
      (* (parallel pool (a e1) (b e2) body), 07 §6: the pool and every branch are scoped in the OUTER
         environment (no branch sees another's name), the names (local ml spellings) are bound in [body]
         only, and MONOMORPHICALLY (the emitted [let a = await ..] is an application, which the value
         restriction would not generalise either). Passes other than Emit read it as a let with those
         scopes, not as a sequential let; Emit lowers it to async/await (11 §4). *)
  | Omit  (* an omitted optional argument [?x] of a call: its [ty] is the parameter's [(option T)]; no value *)
  | Unsafe of expr * string  (* (unsafe_sendable e "reason"), 07 §9: e itself everywhere but the send pass *)

and clause = { pat : pat; guard : expr option; body : expr; remaining_row : string list option; split_or : bool }
(* Some tags: an (Error e) catch-all after handled tags → alias or-pattern (11 §1.2).
   split_or: some or-pattern of [pat] keeps a non-empty set of GADT equations
   common to its alternatives; OCaml keeps none, so Emit prints one arm per alternative *)

and pat =
  | PWild
  | PVar of string
  | PLit of Ast.lit
  | PCtor of string * pat list * bool * string list * string list option
      (* row tag; the qualifying module path as written; an inline record constructor's field names
         in declaration order (its sub-patterns are then one per field, positionally), None otherwise *)
  | PList of pat list
  | PCons of pat * pat
  | PTuple of pat list
  | PRecord of (string * string * bool) list * rpat  (* field, bound variable, mutable field?; the labels' qualifier *)
  | PAs of pat * string
  | POr of pat list

(* a record pattern's written qualifier ([] unqualified) and the record type it matched, so
   emission resolves the module as a field read does (Emit.field_label) *)
and rpat = { rqual : string list; rty : Ty.t option }

(* A parameter's label with its default typed: [POptional (x, Some d)] is [(?x : T = d)]. *)
type plabel = PNone | PLabelled of string | POptional of string * expr option

(* The value an argument supplies to a parameter, for a pass that reads arguments positionally:
   a defaulted optional parameter's [Omit] is its default [d] and [Some e] is [e]; a plain
   optional's [Omit] stays [Omit]; [None] when the argument is neither (an opaque option value). *)
let param_value (l : plabel) (e : expr) : expr option =
  match (l, e.e) with
  | (PNone | PLabelled _ | POptional (_, None)), _ -> Some e
  | POptional (_, Some d), Omit -> Some d
  | POptional (_, Some _), Ctor { ml = "Some"; args = [ x ]; _ } -> Some x
  | POptional (_, Some _), _ -> None

(* A compiler eta-expansion: the [Lambda] [Infer.app] builds for a labelled
   partial application that skips a parameter. Its parameters carry the suffix [$], which no nl
   identifier can contain (the lexer's identifier charset has no [$]), so a user-written lambda is
   never mistaken for one; the emitter contracts only these and prints the names without
   the suffix ([Mlname.value]). *)
let eta_param n = n ^ "$"
let is_eta_param n = String.ends_with ~suffix:"$" n
let is_eta_lambda (ps : (string * Ty.t) list) = ps <> [] && List.for_all (fun (n, _) -> is_eta_param n) ps

type fn = {
  name : string;
  ml : string;
  params : (string * Ty.t) list;
  labels : plabel list;  (* aligned with [params] (Ast.Fn.labels, defaults typed); all [PNone] for a measure. [params] hold the types the body sees: [(option T)] for [(?x : T)] *)
  ret : Ty.t;
  body : expr;
  scheme : Ty.scheme;
  recursive : bool;
  group : int;
  src : int * int;
      (* where the fn is written in its scope: its index among the scope's source items, and the
         number of the scope's other checked tops (not fns or measures) written before it. Erase
         reads it to lay the scope out as if its lemmas had never been written *)
  attrs : Ast.attr list;
  pure : bool;
  rparams : Ast.ty list;  (* the written parameter types, refinements intact *)
  rret : Ast.ty;  (* the written result type *)
  abstracts : (string * Ty.path) list;
      (* a GADT-matching fn's annotation variables as locally abstract constants (written
         name, constant), in order of first appearance; [] for other fns. [params]/[ret] then hold
         the constant-substituted types; [scheme] stays the generalised one *)
  contracts : (string * expr) list;
      (* typed (requires p)/(ensures p) predicates in attribute order, labelled "requires"/"ensures";
         an ensures predicate refers to the result as the local [result] *)
}

type top =
  | TFn of fn list  (* one SCC group *)
  | TMeasure of fn  (* a measure (06 §3): checked and emitted as the function it is; [attrs] = [] *)
  | TPred of { name : string; params : (string * Ty.t) list; body : expr }  (* logic only: emits nothing *)
  | TQualifier of { name : string; params : (string * Ty.t) list; body : expr }
  | TInvariant of { name : string; params : (string * Ty.t) list; body : expr }  (* name: the type it is about *)
  | TVal of { name : string; ml : string; ty : Ty.t; rty : Ast.ty; body : expr; unchecked : (string * string) list }
      (* rty: the written type; unchecked: the val's (sql-unchecked KIND "reason") attributes *)
  | TType of Ast.tydecl list
  | TModule of { name : string; ml : string; sg : sig_item list option; body : top list; site : Loc.span * int list }
  | TModuleApp of {
      name : string; ml : string; functor_ : string list * string; arg : string list * string; site : Loc.span * int list }
      (* (module N (F Arg)): emitted as module N = F (Arg); typed by re-elaborating F's body *)
  | TFunctor of {
      name : string; ml : string; params : (string * string option * sig_item list) list; sg : sig_item list option;
      body : top list; site : Loc.span * int list }
      (* parameter, its signature's name when named, the signature's items *)
  | TSig of { name : string; ml : string; items : sig_item list; site : Loc.span * int list }  (* named (sig Name ...): module type Name *)
  | TOpen of string list * (Loc.span * int list)  (* the module path; the form's span and path *)
  | TTest of string * expr
  | TTestIo of string * expr
  | TProperty of { name : string; binds : (string * expr) list; body : expr; printers : Printer.t list }

(* Signature items are written in the signature's own scope: its types appear as unqualified
   [TCon ({ modpath = []; name }, args)]. *)
and sig_item =
  | SigVal of string * Ty.scheme * sig_written
  | SigType of string * int * Ast.tydef option * Ast.tyattrs * string list
      (* name, arity, definition, declared (type t sendable) / (type t def private), the parameter names as written *)
  | SigMeasure of string * Ty.scheme * Ast.ty list * Ast.ty  (* written parameter types (the matched one, then the extras) and result type; an abstract measure: a val to clients, defined in the body (06 §7.5) *)
  | SigInvariant of { binder : string * Ty.t; wbinder : Ast.ty; body : expr }  (* logic only: emits nothing; wbinder: the binder's type as written *)

(* A sig val as written (06 §7.5): its type, refinements intact, and the span and path of its item. *)
and sig_written = { wty : Ast.ty; wsite : Loc.span * int list; wlemma : bool (* a bodiless (lemma ..) item (06 §5): emits nothing *) }

(* A type declaration as the checker resolved it (Lift and Variance read it): every [(type ..)]
   of the file, module and functor bodies included, with its full path, parameter ids and the
   resolved constructor argument, field and alias types (aliases expanded, refinements erased).
   Recorded before any signature seals the module, so a type a sig makes abstract keeps its body. *)
type typedef = {
  dpath : Ty.path;
  dparams : int list;  (* the type variable ids of the parameters, in order *)
  ddef :
    [ `Variant of (string * Ty.t list) list  (* constructor, argument types *)
    | `Record of (string * Ty.t * bool) list  (* field, type, mutable? *)
    | `Alias of Ty.t
    | `Gadt of (string * (string * int) list * Ty.t list * Ty.t) list
        (* constructor, its own variables (first appearance in the result) as (the name written in the
           gctor, the id), argument types, result type: emission quotes exactly those names *)
    | `Abstract ];
}

(* An (import M (ocaml "file.nli")) the file resolved: the module name, the .nli path as written, its
   items (each with its span in the .nli file) and the form's span and path. *)
type import = { imodule : string; inli : string; iitems : Nli.item list; isite : Loc.span * int list; ipolicies : Sql_policy_item.t list }
(* ipolicies: the .nli file's (sql-policy ..) items *)

(* A declaration the lints (Lint) may report on, with its (lint-allow ..) attributes: [lkind] is "fn",
   "val", "type" or "sigval"; [lname] the module path @ name; [lloc], [lpath] the form's (or the name's) site. *)
type lint_decl = { lkind : string; lname : string list; lloc : Loc.span; lpath : int list; lallow : (string * string) list }

type file = {
  module_name : string;
  file_sig : sig_item list option;
  tops : top list;
  requires : string list;
  require_sites : (string * (Loc.span * int list)) list;  (* each required name -> its (require ..) form *)
  sig_site : (Loc.span * int list) option;  (* the file-level (sig ..) form *)
  binders : (string * Loc.span * int list) list;  (* every local binder: nl spelling (marked: name__n), atom span, path *)
  macro_internal : (string list * string * Ty.scheme) list;
      (* values a macro template references from outside their module although its signature hides
         them (08 §2.3): module path under the file, name, type; sorted. 11 addenda: emitted into
         that module's signature with a (* macro-internal *) comment *)
  typedefs : typedef list;  (* every type declaration of the file in checking order *)
  gadt_heads : string list;
      (* the GADT type paths ([M.N.t], [$param.F.X.t]) a functor parameter's signature declares
         transparently, which [typedefs] does not hold; sorted. The emitter annotates a match on
         them as on the file's own GADTs *)
  pnames : (Sexp.t * string list) list;
      (* identifiers of refinement predicates and contracts denoting a top-level user value: the atom
         node itself (each copy an expansion makes is its own node; copies may share span, mark and
         path) and the value's path (module path @ name), resolved where written (the refinement checker
         reads it) *)
  annots : ((Loc.span * int list) * Ast.ty) list;
      (* every expression annotation [(: e T)]: the node of [e] (span, path) and T as written,
         refinements intact (06 §4.2: checked, then assumed; the refinement checker reads it) *)
  imports : import list;  (* the file's imports in source order *)
  once_types : Ty.path list;
      (* the once types the file declares, its imports declare and its functor parameters'
         signatures declare, in checking order ({!Ty.once}'s [decl] for passes after typing) *)
  nli_refined : Env.refined list;
      (* the refined vals of the file's imported .nli files; the prelude's are
         [Env.refined_prelude] *)
  nli_aliases : (string list * Ast.tydecl) list;
      (* the refined alias declarations of the file's imported .nli files, (module path, declaration
         as written), in import order; the prelude's are
         [Env.prelude_aliases] *)
  lint_decls : lint_decl list;  (* every fn, val, type and sig val of the file with its (lint-allow ..) attributes *)
  uvals : ((Loc.span * int list) * Env.value_info) list;
      (* each occurrence (span, path) of a top-level user value that is polymorphic or
         carries (affine ..)/(borrow ..), with the value as Infer resolved it there (a definition's
         own, a signature's export or a functor parameter's); the Once pass reads it for R-poly and
         borrowed positions *)
  pat_types : (string * Loc.span * int list * Ty.t) list;
      (* each pattern variable ([PVar], [PAs] name) Infer checked, by its
         binder (nl spelling as [binders], atom span, path), with the type it was checked at; the
         Once pass decides a constructor payload binder from it (a prelude, imported or file type) *)
  let_gen : (expr * int list) list;
      (* each generalised [let] initialiser and [letrec] member body, the node itself (physical
         identity, as [pnames]: copies an expansion makes may share span and path), with
         the ids of the type variables its binding generalises: rigid inside it for the send pass
         (07 §5.1) *)
}

(* What the emitter prints: a measure is an ordinary function; preds, qualifiers and invariants
   are logic and vanish (06 §8). Module and functor bodies included. *)
let rec lower_logic (ts : top list) : top list =
  List.filter_map
    (function
      | TMeasure f -> Some (TFn [ f ])
      | TPred _ | TQualifier _ | TInvariant _ -> None
      | TModule m -> Some (TModule { m with body = lower_logic m.body })
      | TFunctor m -> Some (TFunctor { m with body = lower_logic m.body })
      | t -> Some t)
    ts

(* The signature items that exist in OCaml: an abstract measure is a [val] (the body defines it as
   a function); invariants are logic and vanish. *)
let visible_sig (items : sig_item list) : sig_item list =
  List.filter_map
    (function SigMeasure (n, s, ps, r) -> Some (SigVal (n, s, { wty = Ast.TArrow (List.map (fun p -> (None, p)) ps, r); wsite = (Loc.dummy, []); wlemma = false })) | SigInvariant _ -> None | i -> Some i)
    items

(* 06 §5: a fn written as (lemma ..), and a call of a lemma (the emitter drops both, syntactically). *)
let is_lemma (f : fn) = List.mem Ast.Lemma f.attrs

(* A fn's arrow as its scheme has it: labelled, an optional's component its
   payload [T] (the body binds [(option T)] for one without a default), aligned with [rparams]. *)
let fn_arrow (f : fn) =
  let comp (_, t) l =
    match l with
    | PNone -> (Ty.Nolabel, t)
    | PLabelled x -> (Ty.Labelled x, t)
    | POptional (x, Some _) -> (Ty.Optional x, t)
    | POptional (x, None) -> (Ty.Optional x, match Ty.repr t with TCon ({ modpath = []; name = "option" }, [ p ]) -> p | t -> t)
  in
  if List.compare_lengths f.labels f.params = 0 then Ty.larrows (List.map2 comp f.params f.labels) f.ret
  else Ty.arrows (List.map snd f.params) f.ret
let is_lemma_call (e : expr) = match e.e with App ({ e = Var { lemma = true; _ }; _ }, _) -> true | _ -> false
