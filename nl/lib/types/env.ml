(* Environments: local frames over the current module over opened modules over the prelude.

   Lookup order for an unqualified value: local frames (exact (name, mark) match) -> current module
   and opened modules, positionally (03 §4.5, as the emitted OCaml [open]: an open shadows the
   current module's names defined before it, a definition after it shadows the open) -> enclosing
   module scopes -> prelude. "Before" is the order in which the checker registers definitions,
   which is the emission order ([Order.plan]). A marked identifier with no local binder of that mark
   skips local frames and resolves at module level by name; when the macro's defining module is not
   the use site's, [Infer] resolves it there first ([lookup_defsite], 08 §2.3 module hygiene).
   Qualified names resolve their module path first ([lookup_module]) and then look in its tables. *)

type value_info = {
  scheme : Ty.scheme; ml_name : string; attrs : Nli.attr list;
  wty : Ast.ty option;  (* an .nli value's type as written (refinements and sendable intact); None otherwise *)
  origin : [ `Prelude | `Import of string | `User of Loc.span ];
      (* `Import: the .nli path as written in the (import M (ocaml "..")) form *)
  vpath : string list;
      (* a top-level user value: the module path of its definition and its name; an imported .nli
         value: its nl path (module path and name, which [Trust] names audited items by); [] otherwise.
         Only a [`User] value's denotes a definition ({!user_vpath}). *)
}

(* the definition a value denotes: its [vpath] when it is a user value, [] otherwise *)
let user_vpath (v : value_info) = match v.origin with `User _ -> v.vpath | `Prelude | `Import _ -> []

(* the [(catch)] kind of an .nli value, which the emitter wraps; [`Row specs] for [(catch Tag…)], the specs as written ({!Nli.catch_spec}, {!Catch_table}) *)
let catch_kind (v : value_info) = Nli.catch_kind_of v.attrs

(* the [(paid n)] units of an .nli value, which the emitter charges to its [~quota] *)
let paid_of (v : value_info) = Nli.paid_of v.attrs

(* an .nli query val marked [(countable)] (a bare write, so [exec] drops its row count) *)
let countable (v : value_info) = List.mem Nli.Countable v.attrs

(* a value the emitter wraps at every call ([(catch)] or [(paid n)]): Lint and Emit key on the same values *)
let wrapped (v : value_info) = catch_kind v <> None || paid_of v <> None

type ctor_info = {
  cty : string; cargs : Ty.t list; cparams : int list; cresult : Ty.t; tag_index : int; all_tags : string list;
  cgadt : string list option;
      (* a GADT constructor: the written names of [cparams], in order (skolem names); None for
         a variant constructor *)
  cprivate : string option;
      (* its type is [private] to this module (an .nli's or an inner module's sig, 11 §6): the
         module's name, for type/private-ctor; None where it may be built *)
  cfields : string list option;
      (* an inline record constructor: its field names, in declaration
         order, aligned with [cargs]; None for any other constructor *)
}

type field_info = {
  ftype_name : string; fty : Ty.t; fparams : int list; frecord : Ty.t; fmutable : bool; all_fields : string list;
  fprivate : string option;  (* as [cprivate], for a record literal or update of its type *)
}

type tydecl = { tshim : string option; (* OCaml spelling, from (shim ..) on the .nli type item *) tpath : Ty.path; tparams : int list; tdef : [ `Abstract | `Alias of Ty.t | `Variant of string list | `Record of string list | `Gadt of string list (* constructor names, in order *) ];
  tphantom : int list; (* positions of the phantom parameters: the shim spells the type without them *)
  tonce : bool; (* a once type: declared [once], sig-abstract [once] or a .nli [once] item *)
  ttarget : string option (* a .nli type item's (target ocaml|melange); Target_check reads it *) }

type modenv = {
  values : (string, value_info) Hashtbl.t;
  types : (string, tydecl) Hashtbl.t;
  ctors : (string, ctor_info) Hashtbl.t;
  fields : (string, field_info) Hashtbl.t;
  modules : (string, modenv) Hashtbl.t;
  macros : (string, Macro.t) Hashtbl.t;
  hidden : (string, value_info) Hashtbl.t;
      (* values the module's signature filters out, kept for definition-site resolution of its
         macros' templates (08 §2.3 module hygiene); never visible to ordinary lookup *)
  mutable order : string list;  (* definition order of values, types and modules (oldest first) *)
  stamps : (string, int) Hashtbl.t;  (* "v:x" "t:x" "c:X" "f:x" "m:M" -> clock at its latest definition *)
  mutable clock : int;  (* definitions registered so far *)
}

type t = {
  locals : (string * int option * Ty.scheme) list;  (* innermost first; let-bound locals may be polymorphic *)
  cur : modenv;
  path : string list;
  opened : (modenv * int) list;  (* most recently opened first, with [cur.clock] at the open *)
  outer : t option;  (* enclosing module scope *)
  prelude_env : modenv;
}

let new_modenv () =
  {
    values = Hashtbl.create 16; types = Hashtbl.create 8; ctors = Hashtbl.create 8; fields = Hashtbl.create 8;
    modules = Hashtbl.create 4; macros = Hashtbl.create 4; hidden = Hashtbl.create 4; order = []; stamps = Hashtbl.create 16; clock = 0;
  }

(* ---------- .nli -> environment ---------- *)

let builtin_types = [ "int"; "float"; "string"; "char"; "bool"; "unit"; "list"; "option"; "ref"; "array"; "iarray"; "atomic"; "mutex"; "domain_local"; "result" ]

(* Conversion state: one quantified variable per distinct lowercase name; shared across the pieces of one
   declaration so that constructor arguments and the result type use the same variables. *)
type cstate = { mutable tbl : (string * (int * Ty.t)) list; mutable ids : int list (* creation order, reversed *) }

let new_cstate params =
  let st = { tbl = []; ids = [] } in
  List.iter
    (fun n ->
      let id = Ty.fresh_id () in
      st.tbl <- (n, (id, Ty.TVar (ref (Ty.Unbound (id, 1))))) :: st.tbl;
      st.ids <- id :: st.ids)
    params;
  st

let state_scheme st body = { Ty.vars = List.rev st.ids; rvars = []; body }

(* Convert an .nli type. [modpath]: module of the file (for unqualified references to types it declares);
   [declared]: the dotted names (as segment lists) of the types the file declares. Lowercase identifiers
   become quantified variables; refinements, named arguments and [sendable] are erased. *)
let convert_ty ?(aliases : (string list * (string list * Ast.ty)) list = []) ?(prelude_alias = fun _ _ -> None) st ~modpath ~declared (t : Ast.ty) : Ty.t =
  let var n =
    match List.assoc_opt n st.tbl with
    | Some (_, v) -> v
    | None ->
        let id = Ty.fresh_id () in
        let v = Ty.TVar (ref (Ty.Unbound (id, 1))) in
        st.tbl <- (n, (id, v)) :: st.tbl;
        st.ids <- id :: st.ids;
        v
  in
  let path_of p n : Ty.path =
    if p = [] && List.mem n builtin_types then { modpath = []; name = n }
    else if List.mem (p @ [ n ]) declared then { modpath = modpath @ p; name = n }
    else { modpath = p; name = n }
  in
  (* [sub]: an alias body's parameters, bound to the converted arguments; [seen]: the aliases being
     expanded (a cyclic alias stays nominal) *)
  let rec go ~sub ~seen : Ast.ty -> Ty.t = function
    | Ast.TVar n when List.mem_assoc n sub -> List.assoc n sub
    | Ast.TVar n -> if List.mem [ n ] declared then named ~seen [] n [] else var n
    | TName (p, n, args) -> named ~seen p n (List.map (go ~sub ~seen) args)
    | TTuple ts -> Ty.TTuple (List.map (go ~sub ~seen) ts)
    | TArrow (args, r) ->
        let args = List.map (fun (n, a) -> (Ast.lbl_of_name n, go ~sub ~seen a)) args in
        Ty.larrows args (go ~sub ~seen r)
    | TRefine (_, t, _) | TSendable t -> go ~sub ~seen t
    | TResult (t, Row tags) ->
        let t = go ~sub ~seen t in
        let payload = function [] -> None | [ x ] -> Some (go ~sub ~seen x) | xs -> Some (Ty.TTuple (List.map (go ~sub ~seen) xs)) in
        let tags = Ty.sort_tags (List.map (fun (c, ts) -> (c, payload ts)) tags) in
        Ty.result_ t (Ty.TRow { tags; rest = Closed })
    | TResult (t, RowType e) ->
        let t = go ~sub ~seen t in
        Ty.result_ t (go ~sub ~seen e)
  (* an alias the file itself declares is its base type, not a nominal [TCon] (an opaque, variant or
     record name stays nominal) *)
  and named ~seen p n args =
    match List.assoc_opt (p @ [ n ]) aliases with
    | Some (params, body) when (not (List.mem (p @ [ n ]) seen)) && List.length params = List.length args ->
        go ~sub:(List.combine params args) ~seen:((p @ [ n ]) :: seen) body
    | _ -> (
        (* a dotted name the file does not declare whose module is the prelude's names the
           prelude's type; a prelude alias (Decimal.cents) is its base type, as in a .nl file *)
        match (if p <> [] && args = [] && not (List.mem (p @ [ n ]) declared) then prelude_alias p n else None) with
        | Some ty -> ty
        | None -> Ty.TCon (path_of p n, args))
  in
  go ~sub:[] ~seen:[] t

let rec get_module (m : modenv) = function
  | [] -> m
  | s :: rest ->
      let sub =
        match Hashtbl.find_opt m.modules s with
        | Some x -> x
        | None ->
            let x = new_modenv () in
            Hashtbl.replace m.modules s x;
            m.order <- m.order @ [ s ];
            x
      in
      get_module sub rest

let split_dotted n =
  match List.rev (String.split_on_char '.' n) with
  | last :: rev_pre when n <> "" && String.contains n '.' && not (List.mem "" (last :: rev_pre)) && n.[0] >= 'A' && n.[0] <= 'Z' ->
      (List.rev rev_pre, last)
  | _ -> ([], n)

let add_order m n = m.order <- m.order @ [ n ]

(* An .nli value's OCaml name: the shim path when present, else the dotted OCaml path built from the
   module name and the item name as written in the .nli (Mlname maps nl spellings such as
   `hd?`). *)
let nli_ml_name ~modpath name attrs =
  match List.find_map (function Nli.Shim p -> Some p | _ -> None) attrs with
  | Some p -> p
  | None -> String.concat "." (modpath @ [ name ])

(* the OCaml path the forbidden-import check reads. A dotless val shim is emitted qualified by the
   import's path (Emit.var_text), or bare after `open M`, so it names [modpath.shim]; any other name is [nli_ml_name].
   A dotted item [Sub.f] is used as [Imp.Sub.f], emitted [Imp.Sub.shim]: its submodule is kept *)
let nli_checked_ml_name ~modpath name attrs =
  match List.find_map (function Nli.Shim p -> Some p | _ -> None) attrs with
  | Some p when (not (String.contains p '.')) && modpath <> [] -> String.concat "." (modpath @ fst (split_dotted name) @ [ p ])
  | _ -> nli_ml_name ~modpath name attrs

(* A refined .nli value: its qualified nl name ([List.length]), its OCaml name (the [ml] of its uses,
   [Nl_rt.String.to_list] for a shimmed item), its written type and that type as the type checker reads
   it (refinements erased; the sorts of its binders). *)
type refined = { rname : string; rml : string; rty : Ast.ty; rprog : Ty.t; rmp : string list }
(* [rmp]: the module path of the .nli the item is written in, where its unqualified type names
   resolve *)

let nli_declared (items : Nli.item list) =
  List.filter_map
    (function
      | Nli.NType { name; _ } ->
          let p, n = split_dotted name in
          Some (p @ [ n ])
      | _ -> None)
    items

(* The alias items of a .nli file, by declared name (segments), with their parameters and body: the
   [aliases] of {!convert_ty}. *)
let nli_aliases (items : Nli.item list) =
  List.filter_map
    (function
      | Nli.NType { name; params; def = Some (Ast.Alias t); _ } ->
          let p, n = split_dotted name in
          Some (p @ [ n ], (params, t))
      | _ -> None)
    items

(* The refined alias declarations of a .nli file describing module [modpath], each with the module
   path it lives in (its own dotted prefix included) and the declaration as written, refinement
   kept: the checker seeds its type table with them. *)
let refined_alias_decls ~modpath (items : Nli.item list) : (string list * Ast.tydecl) list =
  let aliases = Nli.alias_defs items in
  List.filter_map
    (function
      | Nli.NType { name; params; def = Some (Ast.Alias t); span; _ } when Nli.refined ~aliases t ->
          let p, n = split_dotted name in
          Some (modpath @ p, { Ast.tname = { name = n; mark = None; loc = span; ipath = [] }; tparams = params; tdef = Alias t; derive = []; tallow = []; tonce = false })
      | _ -> None)
    items

(* The qualified key of every type a .nli file describing module [modpath] declares (refined or
   not): a signature written in that .nli resolves such a name only against its own declaration,
   never against a same-named type of the user's file (the user type wins). *)
let nli_type_keys ~modpath (items : Nli.item list) = List.map (fun k -> modpath @ k) (nli_declared items)

let refined_items ?(prelude_alias = fun _ _ -> None) ?(extra = []) ~modpath (items : Nli.item list) =
  let declared = nli_declared items in
  let aliases = nli_aliases items and refined_by = Nli.alias_defs items @ extra in
  let convert_ty = convert_ty ~prelude_alias in
  List.filter_map
    (function
      | Nli.NVal { name; ty; attrs; _ } when Nli.refined ~aliases:refined_by ty ->
          let rprog = convert_ty ~aliases (new_cstate []) ~modpath ~declared ty in
          Some { rname = String.concat "." (modpath @ [ name ]); rml = nli_ml_name ~modpath name attrs; rty = ty; rprog; rmp = modpath }
      | _ -> None)
    items

(* The prelude's once types, filled as the prelude loads. *)
let prelude_once_ref : Ty.path list ref = ref []

(* An .nli val's type scheme as the type checker reads it (Trust lists hand OCaml on this, not on the
   written type) *)
let val_scheme ~prelude_alias ~aliases ~declared ~modpath ty =
  let st = new_cstate [] in
  let body = convert_ty ~prelude_alias ~aliases st ~modpath ~declared ty in
  state_scheme st body

(* every .nli type's parameters and definition as written, by the type's path ((type (slot k r) ..)
   gives k and r), for nl sig; a declared type's [tparams] are only ids *)
let nli_type_decls : (Ty.path, string list * Ast.tydef option) Hashtbl.t = Hashtbl.create 64

(* Load parsed .nli items into [root], the modenv of the module [modpath] the file describes. *)
let load_nli ?(prelude_alias = fun _ _ -> None) ~(origin : [ `Prelude | `Import of string ]) ~(modpath : string list) (root : modenv) (items : Nli.item list) : unit =
  let declared = nli_declared items in
  let aliases = nli_aliases items in
  let convert_ty = convert_ty ~prelude_alias in
  List.iter
    (function
      | Nli.NType { name; params; def; attrs; _ } ->
          let pre, n = split_dotted name in
          let m = get_module root pre in
          let mp = modpath @ pre in
          let tpath : Ty.path = { modpath = mp; name = n } in
          let st = new_cstate params in
          let conv t = convert_ty ~aliases st ~modpath ~declared t in
          let result_ty = conv (Ast.TName (pre, n, List.map (fun p -> Ast.TVar p) params)) in
          let cparams = List.rev st.ids in
          let owner = if List.mem Nli.Private attrs then Some (String.concat "." mp) else None in
          let tdef =
            match def with
            | None -> `Abstract
            | Some (Ast.Alias t) -> `Alias (conv t)
            | Some (Ast.Variant (cs, _)) ->
                let tags = List.map fst cs in
                List.iteri
                  (fun i (c, args) ->
                    let cargs = List.map conv args in
                    Hashtbl.replace m.ctors c { cty = n; cargs; cparams; cresult = result_ty; tag_index = i; all_tags = tags; cgadt = None; cprivate = owner; cfields = None })
                  cs;
                `Variant tags
            | Some (Ast.Record fs) ->
                let names = List.map (fun (f : Ast.field) -> f.fname.name) fs in
                List.iter
                  (fun (f : Ast.field) ->
                    let fty = conv f.fty in
                    Hashtbl.replace m.fields f.fname.name
                      { ftype_name = n; fty; fparams = cparams; frecord = result_ty; fmutable = f.fmutable; all_fields = names; fprivate = owner })
                  fs;
                `Record names
            | Some (Ast.Gadt _) -> `Abstract
          in
          let tparams = cparams in
          let tshim = List.find_map (function Nli.Shim p -> Some p | _ -> None) attrs in
          let tphantom =
            match List.find_map (function Nli.Phantom ns -> Some ns | _ -> None) attrs with
            | Some ns -> List.concat (List.mapi (fun i p -> if List.mem p ns then [ i ] else []) params)
            | None -> []
          in
          let tonce = List.mem Nli.Once attrs in
          let ttarget = List.find_map (function Nli.Target t -> Some t | _ -> None) attrs in
          if tonce && origin = `Prelude then prelude_once_ref := tpath :: !prelude_once_ref;
          Hashtbl.replace nli_type_decls tpath (params, def);
          Hashtbl.replace m.types n { tshim; tpath; tparams; tdef; tphantom; tonce; ttarget };
          add_order m n
      | Nli.NVal { name; ty; attrs; _ } ->
          let pre, n = split_dotted name in
          let m = get_module root pre in
          let scheme = val_scheme ~prelude_alias ~aliases ~declared ~modpath ty in
          let ml_name = nli_ml_name ~modpath name attrs in
          let vpath = match origin with `Import _ -> modpath @ pre @ [ n ] | `Prelude -> [] in
          Hashtbl.replace m.values n { scheme; ml_name; attrs; wty = Some ty; origin = (origin :> [ `Prelude | `Import of string | `User of Loc.span ]); vpath };
          add_order m n)
    items

(* The prelude's refined values, by qualified name; filled with the prelude. *)
let prelude_refined : refined list ref = ref []

(* The prelude's refined alias declarations (module path, declaration as written); filled with the
   prelude. *)
let prelude_aliases_ref : (string list * Ast.tydecl) list ref = ref []

(* The qualified keys of every type the prelude .nli files declare ({!nli_type_keys}). *)
let prelude_type_keys_ref : string list list ref = ref []

(* The prelude's (example ..) texts by qualified name: the nearest preceding val or type
   ([List.hd?], a stdlib item unqualified), the module ([List]) for one before any item; in file order. Filled
   with the prelude; read through {!prelude_examples}. *)
let prelude_examples_ref : (string * string list) list ref = ref []

let example_keys ~mname (exs : Nli.example list) =
  List.map
    (fun (x : Nli.example) ->
      let key = String.concat "." ((if mname = "" then [] else [ mname ]) @ Option.to_list x.eanchor) in
      ((if key = "" then "Stdlib" else key), x.etext))
    exs

(* The unrefined polymorphic values of the prelude .nli files ([List.map]): their written types let
   the refinement checker instantiate their type variables at a call. *)
let prelude_poly : refined list ref = ref []

let rec has_tyvar (t : Ast.ty) =
  match t with
  | TVar _ -> true
  | TName (_, _, a) -> List.exists has_tyvar a
  | TTuple ts -> List.exists has_tyvar ts
  | TArrow (a, r) -> List.exists (fun (_, t) -> has_tyvar t) a || has_tyvar r
  | TRefine (_, b, _) | TSendable b -> has_tyvar b
  | TResult (t, RowType e) -> has_tyvar t || has_tyvar e
  | TResult (t, Row r) -> has_tyvar t || List.exists (fun (_, ts) -> List.exists has_tyvar ts) r

let poly_items ~modpath (items : Nli.item list) =
  let declared = nli_declared items in
  let aliases = nli_aliases items and refined_by = Nli.alias_defs items in
  List.filter_map
    (function
      | Nli.NVal { name; ty = Ast.TArrow _ as ty; attrs; _ } when (not (Nli.refined ~aliases:refined_by ty)) && has_tyvar ty ->
          let rprog = convert_ty ~aliases (new_cstate []) ~modpath ~declared ty in
          Some { rname = String.concat "." (modpath @ [ name ]); rml = nli_ml_name ~modpath name attrs; rty = ty; rprog; rmp = modpath }
      | _ -> None)
    items

(* Parsed once from [Nli.prelude_files]. *)
let prelude_lazy =
  lazy
    (let root = new_modenv () in
     let abstract modpath name arity =
       let ids = List.init arity (fun _ -> Ty.fresh_id ()) in
       { tshim = None; tpath = { Ty.modpath; name }; tparams = ids; tdef = `Abstract; tphantom = []; tonce = false; ttarget = None }
     in
     List.iter
       (fun (n, ar) ->
         Hashtbl.replace root.types n (abstract [] n ar);
         add_order root n)
       [ ("int", 0); ("float", 0); ("string", 0); ("char", 0); ("bool", 0); ("unit", 0); ("list", 1);
         ("option", 1); ("result", 2); ("ref", 1); ("array", 1); ("iarray", 1); ("atomic", 1); ("mutex", 1); ("domain_local", 1) ];
     (* option and result are builtin variants: their constructors live in the prelude (03 §4.1). *)
     let variant name arity ctors =
       let ids = List.init arity (fun _ -> Ty.fresh_id ()) in
       let vars = List.map (fun id -> Ty.TVar (ref (Ty.Unbound (id, 1)))) ids in
       let tags = List.map fst ctors in
       let cresult = Ty.TCon ({ modpath = []; name }, vars) in
       List.iteri
         (fun i (c, args) ->
           let cargs = List.map (List.nth vars) args in
           Hashtbl.replace root.ctors c { cty = name; cargs; cparams = ids; cresult; tag_index = i; all_tags = tags; cgadt = None; cprivate = None; cfields = None })
         ctors;
       Hashtbl.replace root.types name { tshim = None; tpath = { Ty.modpath = []; name }; tparams = ids; tdef = `Variant tags; tphantom = []; tonce = false; ttarget = None }
     in
     variant "option" 1 [ ("None", []); ("Some", [ 0 ]) ];
     variant "result" 2 [ ("Ok", [ 0 ]); ("Error", [ 1 ]) ];
     Hashtbl.replace (get_module root [ "Seq" ]).types "t" (abstract [ "Seq" ] "t" 1);
     List.iter
       (fun (mname, src) ->
         let file = (if mname = "" then "stdlib" else String.uncapitalize_ascii mname) ^ ".nli" in
         match Nli.parse_with_examples ~prelude:true ~file src with
         | Error ds ->
             failwith ("prelude " ^ file ^ ": " ^ String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds))
         | Ok (items, _) when Nli.head_free_vars items <> [] ->
             (* the prelude is held to the import rule *)
             failwith ("prelude " ^ file ^ ": " ^ String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) (Nli.head_free_vars items)))
         | Ok (items, exs) ->
             let modpath = if mname = "" then [] else [ mname ] in
             List.iter
               (fun (key, text) ->
                 prelude_examples_ref :=
                   match List.assoc_opt key !prelude_examples_ref with
                   | Some l -> (key, l @ [ text ]) :: List.remove_assoc key !prelude_examples_ref
                   | None -> !prelude_examples_ref @ [ (key, [ text ]) ])
               (example_keys ~mname exs);
             prelude_refined := !prelude_refined @ refined_items ~modpath items;
             prelude_aliases_ref := !prelude_aliases_ref @ refined_alias_decls ~modpath items;
             prelude_type_keys_ref := !prelude_type_keys_ref @ nli_type_keys ~modpath items;
             prelude_poly := !prelude_poly @ poly_items ~modpath items;
             if mname = "" then load_nli ~origin:`Prelude ~modpath root items else load_nli ~origin:`Prelude ~modpath (get_module root [ mname ]) items)
       Nli.prelude_files;
     root)

let prelude () = Lazy.force prelude_lazy

(* the prelude's examples table, the prelude loaded first *)
let prelude_examples () =
  ignore (prelude ());
  !prelude_examples_ref

(* The prelude's parameterless alias [p.n] (Decimal.cents), as its base type: what an imported .nli's
   dotted type name resolves to when it is not the file's own. An opaque, record or variant prelude
   type is already the same nominal path. *)
let prelude_alias p n =
  let rec find (m : modenv) = function
    | [] -> Some m
    | s :: rest -> Option.bind (Hashtbl.find_opt m.modules s) (fun x -> find x rest)
  in
  match find (prelude ()) p with
  | Some m -> (
      match Hashtbl.find_opt m.types n with
      | Some { tdef = `Alias ty; tparams = []; _ } -> Some ty
      | _ -> None)
  | None -> None

(* The refined alias declarations of an imported .nli ({!refined_alias_decls}), and its records with a field
   whose type is refined, a prelude refined alias (Decimal.cents) included: the refinement checker reads a
   field's refinement from the record's declaration. *)
let prelude_refined_alias_defs () =
  List.filter_map (fun (mp, (d : Ast.tydecl)) -> match d.tdef with Ast.Alias b -> Some (String.concat "." (mp @ [ d.tname.name ]), b) | _ -> None) !prelude_aliases_ref

(* the refined values of an imported .nli: a val typed by a prelude refined alias (Decimal.cents) is one *)
let import_refined_items ~modpath items = refined_items ~prelude_alias ~extra:(prelude_refined_alias_defs ()) ~modpath items

(* the scheme of each val of an imported .nli, as the import loads it ({!val_scheme}) *)
let import_val_scheme ~modpath items =
  let declared = nli_declared items and aliases = nli_aliases items in
  fun ty -> val_scheme ~prelude_alias ~aliases ~declared ~modpath ty

let import_alias_decls ~modpath (items : Nli.item list) : (string list * Ast.tydecl) list =
  let prelude = prelude_refined_alias_defs () in
  let aliases = Nli.alias_defs items @ prelude in
  let records =
    List.filter_map
      (function
        | Nli.NType { name; params; def = Some (Ast.Record fs as r); span; _ } when List.exists (fun (f : Ast.field) -> Nli.refined ~aliases f.fty) fs ->
            let p, n = split_dotted name in
            Some (modpath @ p, { Ast.tname = { name = n; mark = None; loc = span; ipath = [] }; tparams = params; tdef = r; derive = []; tallow = []; tonce = false })
        | _ -> None)
      items
  in
  refined_alias_decls ~modpath items @ records

(* The refined values of the prelude .nli files, sorted by qualified name: the signatures the
   refinement checker reads for their calls (06 §13) and the boundaries [--runtime-checks] checks. *)
let refined_prelude () =
  ignore (prelude ());
  List.sort (fun a b -> compare a.rname b.rname) !prelude_refined

(* The refined alias declarations of the prelude .nli files, in prelude order: (module path,
   declaration as written). The checker seeds its type table with them under the qualified key. *)
let prelude_aliases () =
  ignore (prelude ());
  !prelude_aliases_ref

let prelude_type_keys () =
  ignore (prelude ());
  !prelude_type_keys_ref

let poly_prelude () =
  ignore (prelude ());
  List.sort (fun a b -> compare a.rname b.rname) !prelude_poly

(* ---------- scopes ---------- *)

let empty_module ~parent path =
  let prelude_env = match parent with Some p -> p.prelude_env | None -> prelude () in
  { locals = []; cur = new_modenv (); path; opened = []; outer = parent; prelude_env }

let module_path t = t.path
let current_modenv t = t.cur
let current_order t = t.cur.order

(* Module-level scopes in lookup order, without the prelude. *)
let rec scopes t = (t.cur :: List.map fst t.opened) @ (match t.outer with Some o -> scopes o | None -> [])
let all_scopes t = scopes t @ [ t.prelude_env ]

let first_some f l = List.find_map f l

(* An unqualified name of namespace [ns] ("v" "t" "c" "f" "m"): the current module's definition
   unless an open made after it (in registration order) exports the name, then the enclosing
   scopes, then the prelude. *)
let rec lookup_unq t ns name (get : modenv -> 'a option) : 'a option =
  let opened = List.find_map (fun (m, pos) -> Option.map (fun x -> (x, pos)) (get m)) t.opened in
  match (get t.cur, opened) with
  | Some x, Some (y, pos) ->
      let stamp = Option.value ~default:0 (Hashtbl.find_opt t.cur.stamps (ns ^ ":" ^ name)) in
      if pos >= stamp then Some y else Some x
  | Some x, None -> Some x
  | None, Some (y, _) -> Some y
  | None, None -> ( match t.outer with Some o -> lookup_unq o ns name get | None -> get t.prelude_env)

let lookup_module t path =
  match path with
  | [] -> Some t.cur
  | s :: rest ->
      let rec descend m = function [] -> Some m | s :: r -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> descend m r) in
      Option.bind (lookup_unq t "m" s (fun sc -> Hashtbl.find_opt sc.modules s)) (fun m -> descend m rest)

let lookup_in t ns name path (get : modenv -> 'a option) : 'a option =
  match path with
  | [] -> lookup_unq t ns name get
  | _ -> Option.bind (lookup_module t path) get

let lookup_value t (id : Ast.ident) path =
  let local =
    if path <> [] then None
    else
      List.find_map
        (fun (n, m, scheme) ->
          if n = id.name && m = id.mark then Some { scheme; ml_name = n; attrs = []; wty = None; origin = `User id.loc; vpath = [] }
          else None)
        t.locals
  in
  match local with Some _ as r -> r | None -> lookup_in t "v" id.name path (fun m -> Hashtbl.find_opt m.values id.name)

(* A macro template's free value [name] seen from its definition module [defpath] (a path under
   the file module), by binding identity (08 §2.3 rule 3): the module's own value, exported or
   hidden by its signature; else an enclosing module's value defined before the module that leads
   to [defpath] (its definition stamp); else the prelude. Never the use site's scope. Result: the
   value, whether a signature hides it, and the module it was found in ([None]: the prelude).
   The definition module's own (open)s are not retained, so names it only sees through an open
   are not found. *)
let lookup_defsite t defpath name : (value_info * bool * string list option) option =
  let rec top t = match t.outer with Some o -> top o | None -> t in
  let top = top t in
  let rec descend m = function [] -> Some m | s :: r -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> descend m r) in
  let own m =
    match Hashtbl.find_opt m.values name with
    | Some vi -> Some (vi, false)
    | None -> Option.map (fun vi -> (vi, true)) (Hashtbl.find_opt m.hidden name)
  in
  let before m seg =
    match (Hashtbl.find_opt m.stamps ("v:" ^ name), Hashtbl.find_opt m.stamps ("m:" ^ seg)) with
    | Some v, Some s -> v < s
    | _ -> false
  in
  (* [rev_pre]: the reversed path of the module being searched; [seg]: its child towards [defpath] *)
  let rec ancestors rev_pre seg =
    let path = List.rev rev_pre in
    let found =
      Option.bind (descend top.cur path) (fun m -> if before m seg then own m else None)
    in
    match (found, rev_pre) with
    | Some (vi, h), _ -> Some (vi, h, Some path)
    | None, s :: r -> ancestors r s
    | None, [] -> Option.map (fun vi -> (vi, false, None)) (Hashtbl.find_opt top.prelude_env.values name)
  in
  match Option.bind (descend top.cur defpath) own with
  | Some (vi, h) -> Some (vi, h, Some defpath)
  | None -> (
      match List.rev defpath with
      | seg :: rev_pre -> ancestors rev_pre seg
      | [] -> Option.map (fun vi -> (vi, false, None)) (Hashtbl.find_opt top.prelude_env.values name))

let lookup_ctor t path name = lookup_in t "c" name path (fun m -> Hashtbl.find_opt m.ctors name)
(* a record label as written, [M.f] or [A.B.f], to its module path and its field name;
   an unqualified label is ([], f) *)
let split_label = Ast.split_label

(* a field by its name in module [path]'s field table ([] : by scope) *)
let lookup_field_in t path name = lookup_in t "f" name path (fun m -> Hashtbl.find_opt m.fields name)

(* a field by its label as written: a qualified label [M.f] resolves in [M] *)
let lookup_field t label = let path, name = split_label label in lookup_field_in t path name
let lookup_type t path name = lookup_in t "t" name path (fun m -> Hashtbl.find_opt m.types name)
let bind_local_scheme t (id : Ast.ident) scheme = { t with locals = (id.name, id.mark, scheme) :: t.locals }
let bind_local t (id : Ast.ident) ty = bind_local_scheme t id { Ty.vars = []; rvars = []; body = ty }
let is_local t (id : Ast.ident) = List.exists (fun (n, m, _) -> n = id.name && m = id.mark) t.locals

let stamp t ns name =
  t.cur.clock <- t.cur.clock + 1;
  Hashtbl.replace t.cur.stamps (ns ^ ":" ^ name) t.cur.clock

let add_value t name vi =
  Hashtbl.replace t.cur.values name vi;
  stamp t "v" name;
  add_order t.cur name

let add_type t name d =
  Hashtbl.replace t.cur.types name d;
  stamp t "t" name;
  add_order t.cur name

let add_ctor t name c = Hashtbl.replace t.cur.ctors name c; stamp t "c" name
let add_field t name f = Hashtbl.replace t.cur.fields name f; stamp t "f" name

let add_module t name m =
  Hashtbl.replace t.cur.modules name m;
  stamp t "m" name;
  add_order t.cur name

let open_module t m = { t with opened = (m, t.cur.clock) :: t.opened }
let local_names t = List.map (fun (n, m, _) -> (n, m)) t.locals
let local_types t = List.map (fun (n, _, (s : Ty.scheme)) -> (n, s.body)) t.locals

(* ---------- once types ---------- *)

(* The prelude's once types (those its .nli files declare [once], such as Sql.conn), filled as the prelude loads. *)
let prelude_once () =
  ignore (prelude ());
  !prelude_once_ref

(* Whether the type at [p] is a once type: its declaration, found as [Infer.type_home] finds it (an
   unqualified path in the scopes, a qualified one through its module, a functor parameter's under
   [$param]), or in the module being checked (whose modenv is not yet registered in its parent),
   carries [tonce]. An unknown path is not once. *)
let type_once t (p : Ty.path) =
  let find (m : modenv) = match Hashtbl.find_opt m.types p.name with Some d -> Some d.tonce | None -> None in
  let rec current t = if t.path = p.modpath then find t.cur else match t.outer with Some o -> current o | None -> None in
  match p.modpath with
  | [] -> ( match List.find_map find (all_scopes t) with Some b -> b | None -> false)
  | mp -> (
      match Option.bind (lookup_module t mp) find with
      | Some b -> b
      | None -> Option.value ~default:false (current t))

(* [Ty.once] in [t]: the declared once types are those {!type_once} finds; [affine]: the type
   variable cells a definition with (affine ..) declares once (see {!written_vars}). *)
let once ?(affine = []) t ty = Ty.once ~decl:(type_once t) ~affine:(fun r -> List.memq r affine) ty

(* The written type variables of [pairs] (a written type with the type it resolved to, the same
   shape) and what each resolved to, outermost first; where the shapes part (an alias, a
   refinement erased) the walk stops on that branch. [List.assoc "a"] of the result is the [Ty.t]
   that [a] denotes: a [TVar] cell in a definition's own types, a quantified [TVar] in a scheme's body
   (its id is the quantified variable a call instantiates). *)
let written_vars (pairs : (Ast.ty * Ty.t) list) : (string * Ty.t) list =
  let out = ref [] in
  let rec go (w : Ast.ty) (t : Ty.t) =
    match (w, Ty.repr t) with
    | (TRefine (_, b, _) | TSendable b), _ -> go b t
    | TVar n, t' -> if not (List.mem_assoc n !out) then out := (n, t') :: !out
    | TName (_, _, ws), TCon (_, ts) when List.length ws = List.length ts -> List.iter2 go ws ts
    | TTuple ws, TTuple ts when List.length ws = List.length ts -> List.iter2 go ws ts
    | TArrow (ps, r), _ ->
        let rec spine ps t =
          match (ps, Ty.repr t) with
          | [], t -> go r t
          | (_, p) :: rest, TArrow (_, a, b) -> go p a; spine rest b
          | _ -> ()
        in
        spine ps t
    | TResult (a, e), TCon ({ modpath = []; name = "result" }, [ ta; te ]) -> (
        go a ta;
        match e with RowType e -> go e te | Row _ -> ())
    | _ -> ()
  in
  List.iter (fun (w, t) -> go w t) pairs;
  List.rev !out

(* The (affine ..) type variable names and the (borrow ..) parameter names of a value: a user fn
   (from its attributes), a sig val, a .nli val. [] for anything else. *)
let affine (v : value_info) = List.concat_map (function Nli.Affine ns -> ns | _ -> []) v.attrs
let borrow (v : value_info) = List.concat_map (function Nli.Borrow ns -> ns | _ -> []) v.attrs
