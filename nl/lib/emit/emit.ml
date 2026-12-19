(* OCaml emission (11): expressions, patterns, types and top-level items of a [Tast.file] to
   OCaml source text. [Emit_file] assembles a whole file (name checks, libraries, ocamlformat
   0.28.1, the source map); the two are the only modules that print OCaml text.

   The printer is precedence-free: every non-atomic subexpression in an argument or operand
   position is parenthesised and ocamlformat removes the redundant parentheses. Layout rules that
   change meaning are explicit: a [match] nested in an arm, a [let] body or an [if] branch is
   [begin match ... end]; [do] is [begin e1; e2 end] unless it is a whole function body; [if]
   branches that are [let]/[match]/[do] are [begin ... end] (11 §1.1, §8). Each top-level
   definition is A-normalised ([Anf]) before printing (11 §2). *)

open Tast

(* 06 §5: a call of a lemma, which [Erase] drops before anything is printed *)
let is_lemma_call : expr -> bool = Tast.is_lemma_call

exception Unsupported of string * Loc.span * int list

let sprintf = Printf.sprintf
let concat = String.concat
let paren s = "(" ^ s ^ ")"
let begin_ s = "begin " ^ s ^ " end"

(* ---------- the prelude: which Vars are prelude items, and the names emitted code relies on ---------- *)

let rec find_mod (m : Env.modenv) = function
  | [] -> Some m
  | s :: r -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> find_mod m r)

let prelude_values path =
  match find_mod (Env.prelude ()) path with
  | Some m -> Hashtbl.fold (fun _ (v : Env.value_info) acc -> v :: acc) m.values []
  | None -> []

let rec all_values (m : Env.modenv) =
  Hashtbl.fold (fun _ (v : Env.value_info) acc -> v :: acc) m.values []
  @ Hashtbl.fold (fun _ sub acc -> all_values sub @ acc) m.modules []

let all_prelude_values = lazy (all_values (Env.prelude ()))

(* A [Var] is a prelude item when its module holds a value of that OCaml spelling. An unqualified
   Var may name an item of any prelude module (through [open]); unqualified prelude spellings
   can equal user names ([not]), but user Vars are never marked pure. *)
let is_prelude path ml pure =
  List.exists
    (fun (v : Env.value_info) -> v.ml_name = ml && (path <> [] || List.mem Nli.Pure v.attrs = pure))
    (if path = [] then Lazy.force all_prelude_values else prelude_values path)

(* Unqualified OCaml names emitted prelude calls use: a user value spelled like one gets '_'. *)
let shadow =
  lazy
    (List.filter
       (fun n -> n <> "" && (not (String.contains n '.')) && (match n.[0] with 'a' .. 'z' | '_' -> true | _ -> false))
       (List.map (fun (v : Env.value_info) -> v.ml_name) (Lazy.force all_prelude_values)))

(* Emission context, built per file by [Emit_file.file] and passed to every printer: user module
   names (renamed when they collide with an OCaml module emitted code references) and the module
   path being printed (types are written relative). *)
type ectx = {
  user_mods : string list;
  cur_path : string list;
  opens : string list list;  (* the modules opened so far in the scope being printed, innermost first *)
  scope_types : string list;  (* the types declared so far in this module and its enclosing ones (not other modules') *)
  mut_set : string list;  (* nl names spelled [_mut] (Mlname.mut_names) *)
  type_names : string list;  (* every type the file declares, for [type a.] names *)
  macro_internal : (string list * string * Ty.scheme) list;  (* Tast.file.macro_internal *)
  decl_params : (string * string list) list;
      (* type parameters of the file's type declarations, by name: a signature's transparent type
         repeats a definition of the file, whose parameter names its body uses *)
  gadt_defs : (string * (string * (string * int) list * Ty.t list * Ty.t) list) list;
      (* the file's GADT types (Tast.file.typedefs) by full path ([M.N.t]), with the checker's
         constructors (own variables as (written name, id), resolved arguments and result): a match
         on one is annotated with its type, and a constructor's variables are quoted from the
         checker's written names *)
  import_shims : (Ty.path * string) list;
      (* the (shim ..) of every type item of the file's imported .nli files, by the type's path:
         [type_shim] spells the type with it *)
  import_phantoms : (Ty.path * int list) list;  (* phantom parameter positions of the imports' shimmed types *)
  inline_types : (string * string) list;
      (* module mode: Rt_inline_eio.types, the concrete OCaml type of each inlined runtime type;
         [type_shim] spells a type whose shim is a key with its value. [] in project mode *)
  gadt_heads : string list;  (* GADT types declared outside the file's typedefs (Tast.file.gadt_heads) *)
}

let empty_ctx = { user_mods = []; cur_path = []; opens = []; scope_types = []; mut_set = []; type_names = []; macro_internal = []; decl_params = []; gadt_defs = []; gadt_heads = []; import_shims = []; import_phantoms = []; inline_types = [] }

let uv ec n = Mlname.user_value ~muts:ec.mut_set ~shadow:(Lazy.force shadow) n
let mod_seg ec s = if List.mem s ec.user_mods then Mlname.user_module s else s
let qualify ec mods name = concat "." (List.map (mod_seg ec) mods @ [ name ])

let binops =
  [ ("+", "+"); ("-", "-"); ("*", "*"); ("/", "/"); ("mod", "mod"); ("+.", "+."); ("-.", "-."); ("*.", "*.");
    ("/.", "/."); ("**", "**"); ("=", "="); ("<>", "<>"); ("<", "<"); ("<=", "<="); (">", ">"); (">=", ">=");
    ("^", "^"); ("@", "@"); ("::", "::"); ("<=>", "=") ]

(* An operator used as a value (11 §1.1). *)
let op_value = function
  | "::" -> Some "(fun a b -> a :: b)"
  | "=>" -> Some "(fun a b -> (not a) || b)"
  | "and" -> Some "( && )"
  | "or" -> Some "( || )"
  | "neg" -> Some "( ~- )"
  | "negf" -> Some "( ~-. )"
  | op -> Option.map (fun o -> "( " ^ o ^ " )") (List.assoc_opt op binops)

let prelude_spelling ml =
  match List.rev (String.split_on_char '.' ml) with
  | last :: rev_mods when String.exists (fun c -> c = '-' || c = '?' || c = '!') last ->
      concat "." (List.rev rev_mods @ [ Mlname.value last ])
  | _ -> ml

(* A Var that is a user value whatever its spelling: unqualified, not an interop item, not pure (user
   Vars are never marked pure). [var_text] and Emit_file.free_names share it. *)
let user_var ~path ~nli ~pure = path = [] && nli = None && not pure

let var_text ?(user = false) ec path ml pure =
  if (not user) && is_prelude path ml pure then
    match op_value ml with Some o when path = [] -> o | _ -> prelude_spelling ml
  else
    match path with
    | [] when String.contains ml '.' -> (
        (* an imported interop value reached through (open M): its OCaml name is already qualified,
           and the module keeps its capitalisation *)
        match List.rev (String.split_on_char '.' ml) with
        | name :: (_ :: _ as rev_mods) -> qualify ec (List.rev rev_mods) (uv ec name)
        | _ -> uv ec ml)
    | [] -> uv ec ml
    | _ -> (
        (* a functor parameter's value is spelled [X.v] already *)
        match List.rev (String.split_on_char '.' ml) with
        | name :: (_ :: _ as rev_mods) -> qualify ec (List.rev rev_mods) (uv ec name)
        | _ -> qualify ec path (uv ec ml))

(* ---------- types ---------- *)

(* Type-variable names of one definition: cells in order of first appearance. [quote]: ['a]
   (ordinary annotations) or [a] (the locally abstract [type a.] form). Unknown cells print [_].
   [abs]: a GADT-matching fn's locally abstract constants ([Tast.fn.abstracts]) and the
   names they print as, picked first from their written names; [] for every other definition. *)
type tvars = { mutable cells : (Ty.tv ref * string) list; quote : bool; mutable abs : (Ty.path * string) list }

let tvars_of ?(abstracts = []) ec ~quote tys =
  let tv = { cells = []; quote; abs = [] } in
  (* a name distinct from every declared type, which the [type a.] form would shadow, and from the
     names already taken *)
  let pick base =
    let taken n = List.mem n ec.type_names || List.exists (fun (_, m) -> m = n) tv.abs || List.exists (fun (_, m) -> m = n) tv.cells in
    let rec go k = let n = if k = 0 then base else base ^ string_of_int k in if taken n then go (k + 1) else n in
    go 0
  in
  List.iter (fun (n, p) -> tv.abs <- tv.abs @ [ (p, pick n) ]) abstracts;
  let rec go t =
    match Ty.repr t with
    | Ty.TVar r ->
        if not (List.mem_assq r tv.cells) then tv.cells <- tv.cells @ [ (r, pick (Ty.var_name (List.length tv.cells))) ]
    | TCon (_, a) | TTuple a -> List.iter go a
    | TArrow (_, a, b) -> go a; go b
    | TRow r -> List.iter (fun (_, p) -> Option.iter go p) (Ty.view_row r).tags
  in
  List.iter go tys;
  tv

let rec common_strip a b = match (a, b) with x :: a', y :: b' when x = y -> common_strip a' b' | _ -> a

(* The OCaml spelling of the type at [p] from a (shim ..) on its .nli type item: the file's imports
   first, then the prelude (a user module's type never is a prelude one); in module mode a shim naming
   an inlined runtime type is its concrete type ([inline_types]) *)
let type_shim ec (p : Ty.path) =
  let shim =
    match List.assoc_opt p ec.import_shims with
    | Some s -> Some s
    | None -> (
        match p.modpath with
        | m :: _ when List.mem m ec.user_mods -> None
        | _ -> (
            match find_mod (Env.prelude ()) p.modpath with
            | Some m -> Option.bind (Hashtbl.find_opt m.types p.name) (fun (d : Env.tydecl) -> d.tshim)
            | None -> None))
  in
  Option.map (fun s -> Option.value (List.assoc_opt s ec.inline_types) ~default:s) shim

(* The positions of the parameters of [p] its shim spells without (phantom), for a type with a shim;
   [] otherwise *)
let type_phantom ec (p : Ty.path) =
  match List.assoc_opt p ec.import_phantoms with
  | Some l -> l
  | None -> (
      match p.modpath with
      | m :: _ when List.mem m ec.user_mods -> []
      | _ -> (
          match find_mod (Env.prelude ()) p.modpath with
          | Some m -> (match Hashtbl.find_opt m.types p.name with Some d when d.tshim <> None -> d.tphantom | _ -> [])
          | None -> []))

let drop_phantom ec p args =
  match type_phantom ec p with [] -> args | ph -> List.filteri (fun i _ -> not (List.mem i ph)) args

(* [import_shims] of a file's imports ([Tast.file.imports]) *)
let import_shims (imports : Tast.import list) =
  List.concat_map
    (fun (i : Tast.import) ->
      let root = String.split_on_char '.' i.imodule in
      List.filter_map
        (function
          | Nli.NType { name; attrs; _ } -> (
              match (List.find_map (function Nli.Shim p -> Some p | _ -> None) attrs, List.rev (String.split_on_char '.' name)) with
              | Some shim, n :: rev_pre -> Some (({ Ty.modpath = root @ List.rev rev_pre; name = n } : Ty.path), shim)
              | _ -> None)
          | Nli.NVal _ -> None)
        i.iitems)
    imports

(* [import_phantoms] of a file's imports *)
let import_phantoms (imports : Tast.import list) =
  List.concat_map
    (fun (i : Tast.import) ->
      let root = String.split_on_char '.' i.imodule in
      List.filter_map
        (function
          | Nli.NType { name; params; attrs; _ } when List.exists (function Nli.Shim _ -> true | _ -> false) attrs -> (
              match (List.find_map (function Nli.Phantom ns -> Some ns | _ -> None) attrs, List.rev (String.split_on_char '.' name)) with
              | Some ns, n :: rev_pre ->
                  let pos = List.concat (List.mapi (fun k p -> if List.mem p ns then [ k ] else []) params) in
                  Some (({ Ty.modpath = root @ List.rev rev_pre; name = n } : Ty.path), pos)
              | _ -> None)
          | _ -> None)
        i.iitems)
    imports

(* a type text holding [->] or [*] outside parentheses and brackets (only a type shim's can, where a
   single type is printed) is parenthesised where it is applied, a type argument, a tuple component or
   an arrow side *)
let compound_type s =
  let n = String.length s in
  let rec go i depth =
    i < n
    &&
    match s.[i] with
    | '(' | '[' -> go (i + 1) (depth + 1)
    | ')' | ']' -> go (i + 1) (depth - 1)
    | '*' when depth = 0 -> true
    | '-' when depth = 0 && i + 1 < n && s.[i + 1] = '>' -> true
    | _ -> go (i + 1) depth
  in
  go 0 0

let paren_compound s = if compound_type s then "(" ^ s ^ ")" else s

let apply_args args name =
  match args with [] -> name | [ a ] -> a ^ " " ^ name | xs -> "(" ^ concat ", " xs ^ ") " ^ name

let rec take n l = if n <= 0 then [] else match l with [] -> [] | x :: l -> x :: take (n - 1) l
let unsupported msg = raise (Unsupported (msg, Loc.dummy, []))

(* An error-row tag as an OCaml polymorphic variant tag, mangled as a constructor name (`Not-cancelable` is
   `` `Not_cancelable ``). *)
let row_tag c = "`" ^ Mlname.ctor c

let rec ty ec tv t =
  match Ty.repr t with
  | Ty.TVar r -> ( match List.assq_opt r tv.cells with Some n -> if tv.quote then "'" ^ n else n | None -> "_")
  | TArrow (l, a, b) ->
      let res = match Ty.repr b with Ty.TArrow _ | TTuple (_ :: _ :: _) -> ty ec tv b | _ -> paren_compound (ty ec tv b) in
      (match l with Ty.Nolabel -> "" | Labelled x -> x ^ ":" | Optional x -> "?" ^ x ^ ":") ^ ty_arg ec tv a ^ " -> " ^ res
  | TTuple [] -> "unit"
  | TTuple ts -> concat " * " (List.map (ty_arg ec tv) ts)
  | TRow r -> row ec tv r
  (* a locally abstract constant prints its picked name; an arm-local one (or a constant of
     another definition) is [_]: a [$abs] path never reaches OCaml as a module path *)
  | TCon (p, _) when Ty.is_abstract p -> (
      match List.assoc_opt p tv.abs with Some n when not (Ty.is_arm_local p) -> n | _ -> "_")
  | TCon ({ modpath = []; name = "result" }, [ a; e ]) -> sprintf "(%s, %s) result" (ty ec tv a) (ty ec tv e)
  | TCon (p, args) -> (
      let args = List.map (ty_arg ec tv) args in
      match (p.modpath, p.name) with
      | [], "mutex" -> apply_args args "Nl_rt.Guard.t"
      | [], "domain_local" -> apply_args args "Domain.DLS.key"
      | [], ("iarray" | "atomic") -> apply_args args (if p.name = "iarray" then "Nl_rt.Iarray.t" else "Atomic.t")
      | [ "Eio" ], "env" -> "Eio_unix.Stdenv.base"
      | "$param" :: _ :: rest, n -> apply_args args (qualify ec rest (Mlname.value n))
      | mp, n -> (
          match type_shim ec p with
          | Some s -> apply_args (drop_phantom ec p args) (if args = [] then s else paren_compound s)
          | None -> apply_args args (qualify ec (common_strip mp ec.cur_path) (Mlname.value n))))

and ty_arg ec tv t = match Ty.repr t with Ty.TArrow _ | TTuple (_ :: _ :: _) -> paren (ty ec tv t) | _ -> paren_compound (ty ec tv t)

(* A closed error row as a closed polymorphic variant (11 §1.2); tags are name-sorted. *)
and row ec tv r =
  let r = try Ty.repr_row r with Ty.Row_payload_mismatch (c, _, _) -> unsupported ("row tag " ^ c ^ " has two payloads") in
  (match r.rest with Closed -> () | RVar _ -> unsupported "an open error row reached emission");
  let tag (c, p) =
    match p with
    | None -> row_tag c
    | Some p -> (
        match Ty.repr p with
        | Ty.TTuple (_ :: _ :: _ as ts) -> sprintf "%s of %s" (row_tag c) (concat " * " (List.map (ty_arg ec tv) ts))
        | _ -> sprintf "%s of %s" (row_tag c) (ty_arg ec tv p))
  in
  match Ty.sort_tags r.tags with [] -> "[ ]" | tags -> "[ " ^ concat " | " (List.map tag tags) ^ " ]"

(* The context seen by the top-level form [t]: the opens and the declared types so far in its scope. *)
let enter ec (t : Tast.top) =
  match t with
  | TOpen (p, _) -> { ec with opens = p :: ec.opens }
  | TType ds -> { ec with scope_types = List.map (fun (d : Ast.tydecl) -> d.tname.name) ds @ ec.scope_types }
  | _ -> ec

(* The base type of the prelude alias [p.n] (a refined [.nli] alias), if it is one. *)
let prelude_alias_base ec p n =
  let find mp0 =
    List.find_map
      (fun (mp, (d : Ast.tydecl)) ->
        if mp = mp0 && d.tname.name = n then match d.tdef with Ast.Alias (Ast.TRefine (_, b, _)) -> Some b | Ast.Alias b -> Some b | _ -> None else None)
      (Env.prelude_aliases ())
  in
  (* unqualified: a type the file declares by that name wins, else the innermost open that holds the alias *)
  if p <> [] then find p
  else if List.mem n ec.scope_types then None
  else List.find_map find ec.opens

(* Surface types (type declarations, signature type definitions). A bare lowercase name is a
   type variable only when it is a parameter of the declaration ([params]); otherwise it names a
   type, as the checker resolves it. *)
let rec ast_ty ec ~params (t : Ast.ty) =
  let ast_ty_arg = ast_ty_arg ec ~params and ast_ty = ast_ty ec ~params in
  match t with
  | Ast.TVar n -> (
      if List.mem n params then "'" ^ n
      else match prelude_alias_base ec [] n with Some b -> ast_ty b | None -> Mlname.value n)
  | TName (p, n, args) -> (
      let args = List.map ast_ty_arg args in
      match (p, n) with
      | [], "mutex" -> apply_args args "Nl_rt.Guard.t"
      | [], "domain_local" -> apply_args args "Domain.DLS.key"
      | [], ("iarray" | "atomic") -> apply_args args (if n = "iarray" then "Nl_rt.Iarray.t" else "Atomic.t")
      | [ "Eio" ], "env" -> "Eio_unix.Stdenv.base"
      (* a prelude alias is its base type; no OCaml module holds the alias *)
      | p, n when prelude_alias_base ec p n <> None -> ast_ty (Option.get (prelude_alias_base ec p n))
      | p, n -> (
          match type_shim ec { Ty.modpath = p; name = n } with
          | Some s -> apply_args (drop_phantom ec { Ty.modpath = p; name = n } args) (if args = [] then s else paren_compound s)
          | None -> apply_args args (qualify ec p (Mlname.value n))))
  | TTuple [] -> "unit"
  | TTuple ts -> concat " * " (List.map ast_ty_arg ts)
  | TArrow (args, r) ->
      let mark n = match Ast.lbl_of_name n with Ty.Nolabel -> "" | Labelled x -> x ^ ":" | Optional x -> "?" ^ x ^ ":" in
      let rec bare (t : Ast.ty) = match t with TRefine (_, t, _) | TSendable t -> bare t | t -> t in
      let res = match bare r with Ast.TArrow _ | TTuple (_ :: _ :: _) -> ast_ty r | _ -> paren_compound (ast_ty r) in
      concat " -> " (List.map (fun (n, a) -> mark n ^ ast_ty_arg a) args @ [ res ])
  | TRefine (_, t, _) | TSendable t -> ast_ty t
  | TResult (t, RowType e) -> sprintf "(%s, %s) result" (ast_ty t) (ast_ty e)
  | TResult (t, Row tags) ->
      let tag (c, ts) =
        match ts with [] -> row_tag c | ts -> sprintf "%s of %s" (row_tag c) (concat " * " (List.map ast_ty_arg ts))
      in
      let tags = List.sort (fun (a, _) (b, _) -> String.compare a b) tags in
      sprintf "(%s, %s) result" (ast_ty t) (if tags = [] then "[ ]" else "[ " ^ concat " | " (List.map tag tags) ^ " ]")

and ast_ty_arg ec ~params t =
  match t with
  | Ast.TArrow _ | TTuple (_ :: _ :: _) -> paren (ast_ty ec ~params t)
  | TRefine (_, t, _) | TSendable t -> ast_ty_arg ec ~params t
  | _ -> paren_compound (ast_ty ec ~params t)

let type_params = function [] -> "" | [ p ] -> "'" ^ p ^ " " | ps -> "(" ^ concat ", " (List.map (( ^ ) "'") ps) ^ ") "

(* A GADT's parameters are anonymous ([type _ expr], [type (_, _) vec]): its constructors give
   each index per constructor. *)
let gadt_params = function [] -> "" | [ _ ] -> "_ " | ps -> "(" ^ concat ", " (List.map (fun _ -> "_") ps) ^ ") "

let decl_params params (d : Ast.tydef) = match d with Gadt _ -> gadt_params params | _ -> type_params params

(* The checker's definition of the GADT [name] declared at [tpath] (full path, [M.N.t]): exactly
   there, else (a signature's copy of a definition) the one GADT of that name with the same
   constructors. *)
let gadt_def ec ~tpath name (gs : Ast.gctor list) =
  match List.assoc_opt tpath ec.gadt_defs with
  | Some d -> Some d
  | None -> (
      let ctors = List.map (fun (g : Ast.gctor) -> g.gname.name) gs in
      let last k = match List.rev (String.split_on_char '.' k) with n :: _ -> n | [] -> k in
      match List.filter (fun (k, d) -> last k = name && List.map (fun (c, _, _, _) -> c) d = ctors) ec.gadt_defs with
      | [ (_, d) ] -> Some d
      | _ -> None)

(* a GADT constructor's own type variables, quoted in its OCaml declaration: exactly the
   written names the checker recorded for the constructor's own variables ([Tast.typedef] `Gadt,
   in [cparams] order), nothing else; a written name that resolved to a type (of the file, of any
   module) is not one, whatever its spelling. Without the checker's definition (not expected), the
   names that are not types of the file. *)
let gadt_ctor_vars ec ?def (g : Ast.gctor) =
  match Option.bind def (List.find_opt (fun (c, _, _, _) -> c = g.gname.name)) with
  | Some (_, vars, _, _) -> List.map fst vars
  | None ->
      let acc = ref [] in
      let add n = if not (List.mem n !acc) then acc := !acc @ [ n ] in
      let rec go (t : Ast.ty) =
        match t with
        | Ast.TVar n -> if not (List.mem n ec.type_names) then add n
        | TName (_, _, a) | TTuple a -> List.iter go a
        | TArrow (a, r) -> List.iter (fun (_, x) -> go x) a; go r
        | TRefine (_, t, _) | TSendable t -> go t
        | TResult (t, RowType e) -> go t; go e
        | TResult (t, Row tags) -> go t; List.iter (fun (_, ts) -> List.iter go ts) tags
      in
      go g.gresult;
      List.iter (fun (_, t) -> go t) g.gargs;
      !acc

(* One GADT constructor [C : t1 * t2 -> r]; argument names are dropped and a tuple or arrow
   argument is parenthesised ([(int * int) -> t] stays one argument). *)
let gadt_ctor ec ?def (g : Ast.gctor) =
  let params = gadt_ctor_vars ec ?def g in
  let args = match g.gargs with [] -> "" | xs -> concat " * " (List.map (fun (_, t) -> ast_ty_arg ec ~params t) xs) ^ " -> " in
  Mlname.ctor g.gname.name ^ " : " ^ args ^ ast_ty ec ~params g.gresult

(* [{ f : t; .. }]: a record type's definition, or an inline record constructor's payload *)
let record_def ast_ty (fs : Ast.field list) =
  "{ "
  ^ concat "; "
      (List.map (fun (f : Ast.field) -> (if f.fmutable then "mutable " else "") ^ Mlname.value f.fname.name ^ " : " ^ ast_ty f.fty) fs)
  ^ " }"

(* [tpath]: the declared type's full path ([M.N.t]) and name, for a GADT's checker definition *)
let tydef ec ~tpath ~params (d : Ast.tydef) =
  let ast_ty_arg = ast_ty_arg ec ~params and ast_ty = ast_ty ec ~params in
  match d with
  | Variant ([], _) -> "|"
  | Variant (cs, inl) ->
      concat " | "
        (List.map
           (fun (c, args) ->
             Mlname.ctor c
             ^
             match List.assoc_opt c inl with
             | Some fs -> " of " ^ record_def ast_ty fs
             | None -> if args = [] then "" else " of " ^ concat " * " (List.map ast_ty_arg args))
           cs)
  | Record fs -> record_def ast_ty fs
  | Alias t -> ast_ty t
  | Gadt gs ->
      let def = gadt_def ec ~tpath:(fst tpath) (snd tpath) gs in
      concat " | " (List.map (gadt_ctor ec ?def) gs)

let type_decls ec (ds : Ast.tydecl list) =
  "type "
  ^ concat " and "
      (List.map
         (fun (d : Ast.tydecl) ->
           decl_params d.tparams d.tdef ^ Mlname.value d.tname.name ^ " = " ^ tydef ec ~tpath:(concat "." (ec.cur_path @ [ d.tname.name ]), d.tname.name) ~params:d.tparams d.tdef)
         ds)

(* ---------- expressions ---------- *)

type ctx = { ec : ectx; fname : string; tv : tvars }

(* An OCaml string literal; UTF-8 bytes stay as written, only quotes, backslashes and control
   characters are escaped. *)
let string_lit s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 32 || Char.code c = 127 -> Buffer.add_string b (sprintf "\\%03d" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let lit = function
  | Ast.LInt n -> string_of_int n
  | LFloat s -> if String.exists (fun c -> c = '.' || c = 'e' || c = 'E') s then s else s ^ "."
  | LString s -> string_lit s
  | LChar c -> sprintf "%C" c
  | LBool b -> string_of_bool b
  | LUnit -> "()"

let negative_lit = function Ast.LInt n -> n < 0 | LFloat s -> s <> "" && s.[0] = '-' | _ -> false

let rec atomic (e : expr) =
  match e.e with
  | Lit l -> not (negative_lit l)
  | Assert _ | Assume _ -> true
  | Var _ | List _ | Tuple _ | Record _ | Field _ | Do _ | Coerce _ | RuntimeCheck _ -> true
  | Unsafe (x, _) -> atomic x
  | Ctor { args = []; _ } -> true
  | Update (r, [], _) -> atomic r
  | Update _ -> true
  | _ -> false

(* A constructor of a prelude (.nli) variant type with a (shim "M.t") is spelled M.C, in expressions
   and patterns alike (the type is spelled by the shim). [path] is the module path as written. *)
let shimmed_ctor ec path ml =
  match path with
  | m :: _ when not (List.mem m ec.user_mods) -> (
      match find_mod (Env.prelude ()) path with
      | Some pm -> (
          match Hashtbl.find_opt pm.ctors ml with
          | Some ci -> (
              match Option.bind (Hashtbl.find_opt pm.types ci.cty) (fun (d : Env.tydecl) -> d.tshim) with
              | Some shim -> (
                  match List.rev (String.split_on_char '.' shim) with
                  | _ :: (_ :: _ as rev_mods) -> Some (concat "." (List.rev rev_mods @ [ Mlname.ctor ml ]))
                  | _ -> None)
              | None -> None)
          | None -> None)
      | None -> None)
  | _ -> None

(* a qualified label's OCaml spelling: the module of the record type's (shim ..) when it
   has one, else the module path as constructors spell it ([qualify]); an unqualified label stays bare.
   Never left to OCaml's type-directed disambiguation. *)
let field_label ec path (rty : Ty.t option) n =
  if path = [] then Mlname.value n
  else
    let shim_mod =
      match Option.map Ty.repr rty with
      | Some (TCon (p, _)) -> (
          match type_shim ec p with
          | Some s -> ( match List.rev (String.split_on_char '.' s) with _ :: (_ :: _ as rm) -> Some (concat "." (List.rev rm)) | _ -> None)
          | None -> None)
      | _ -> None
    in
    match shim_mod with Some m -> m ^ "." ^ Mlname.value n | None -> qualify ec path (Mlname.value n)

let ctor_name ec ml path is_row =
  if is_row then row_tag ml
  else match shimmed_ctor ec path ml with Some n -> n | None -> qualify ec path (Mlname.ctor ml)

(* Patterns never qualified user constructors (OCaml resolves them by type); only shimmed prelude ones are. *)
let pat_ctor ec c path row = match shimmed_ctor ec path c with Some n when not row -> n | _ -> ctor_name ec c [] row

let rec pat ec (p : pat) =
  match p with
  | PWild -> "_"
  | PVar n -> uv ec n
  | PLit l -> lit l
  | PCtor (c, ps, row, path, Some _) when List.for_all (fun p -> p = PWild) ps -> pat_ctor ec c path row ^ " _"
  | PCtor (c, ps, row, path, Some names) ->
      (* an inline record payload: the listed fields (punned when bound to their own name), the
         others left open *)
      let fs = List.filter_map (fun (n, p) -> if p = PWild then None else Some (n, p)) (List.combine names ps) in
      let field (n, p) = match p with PVar v when uv ec v = Mlname.value n -> uv ec v | _ -> Mlname.value n ^ " = " ^ pat ec p in
      pat_ctor ec c path row ^ " { " ^ concat "; " (List.map field fs) ^ (if List.length fs < List.length names then "; _ }" else " }")
  | PCtor (c, [], row, path, _) -> pat_ctor ec c path row
  | PCtor (c, [ a ], row, path, _) -> pat_ctor ec c path row ^ " " ^ pat_arg ec a
  | PCtor (c, ps, row, path, _) -> pat_ctor ec c path row ^ " (" ^ concat ", " (List.map (pat ec) ps) ^ ")"
  | PList [] -> "[]"
  | PList ps -> "[ " ^ concat "; " (List.map (pat ec) ps) ^ " ]"
  | PCons (a, b) -> paren (pat_arg ec a ^ " :: " ^ pat ec b)
  | PTuple ps -> paren (concat ", " (List.map (pat ec) ps))
  | PRecord (fs, { rqual = fp; rty }) ->
      (* always open ([; _]): nl record patterns may omit fields, OCaml warns (9) unless marked *)
      "{ " ^ concat "; " (List.map (fun (f, v, _) -> if fp = [] && Mlname.value f = uv ec v then uv ec v else field_label ec fp rty f ^ " = " ^ uv ec v) fs) ^ "; _ }"
  | PAs (p, n) -> paren (pat ec p ^ " as " ^ uv ec n)
  | POr ps -> paren (concat " | " (List.map (pat ec) ps))

and pat_arg ec p = match p with PCtor (_, _ :: _, _, _, _) -> paren (pat ec p) | PLit l when negative_lit l -> paren (pat ec p) | _ -> pat ec p

(* The or-free patterns a pattern stands for, left to right (every or-pattern in
   it expanded): a clause whose or-pattern refines (Tast.clause.split_or) is one arm per
   alternative, since OCaml keeps no equation of an or-pattern. *)
let rec or_alternatives (p : pat) : pat list =
  let product ps =
    List.fold_right (fun p acc -> List.concat_map (fun a -> List.map (fun rest -> a :: rest) acc) (or_alternatives p)) ps [ [] ]
  in
  match p with
  | POr ps -> List.concat_map or_alternatives ps
  | PCtor (n, args, tag, q, f) -> List.map (fun args -> PCtor (n, args, tag, q, f)) (product args)
  | PList ps -> List.map (fun ps -> PList ps) (product ps)
  | PTuple ps -> List.map (fun ps -> PTuple ps) (product ps)
  | PCons (a, b) -> List.map (function [ a; b ] -> PCons (a, b) | _ -> assert false) (product [ a; b ])
  | PAs (q, n) -> List.map (fun q -> PAs (q, n)) (or_alternatives q)
  | PWild | PVar _ | PLit _ | PRecord _ -> [ p ]

let rec expr c (e : expr) : string =
  match e.e with
  | Lit l -> lit l
  | Var _ when wrapped_of e <> None -> catch_eta c e e []
  | Var { ml; path; pure; nli; _ } -> var_text ~user:(user_var ~path ~nli ~pure) c.ec path ml pure
  | Ctor { ml; path; args; row_tag; fields = Some fs } ->
      (* an inline record payload, its fields in the order written *)
      ctor_name c.ec ml path row_tag ^ " { " ^ concat "; " (List.map (fun (n, i) -> Mlname.value n ^ " = " ^ arg c (List.nth args i)) fs) ^ " }"
  | Ctor { ml; path; args; row_tag; fields = None } -> (
      let name = ctor_name c.ec ml path row_tag in
      match args with
      | [] -> name
      | [ a ] -> name ^ " " ^ arg c a
      | xs -> name ^ " (" ^ concat ", " (List.map (arg c) xs) ^ ")")
  | App (f, args) -> app c e f args
  | List [] -> "[]"
  | List xs -> "[ " ^ concat "; " (List.map (arg c) xs) ^ " ]"
  | Tuple xs -> paren (concat ", " (List.map (arg c) xs))
  | Record (fs, fp) -> "{ " ^ concat "; " (List.map (fun (n, x) -> field_label c.ec fp (Some e.ty) n ^ " = " ^ arg c x) fs) ^ " }"
  | Update (r, [], _) -> expr c r
  | Update (r, fs, fp) -> "{ " ^ arg c r ^ " with " ^ concat "; " (List.map (fun (n, x) -> field_label c.ec fp (Some r.ty) n ^ " = " ^ arg c x) fs) ^ " }"
  | Field (x, n, _, fp) -> arg c x ^ "." ^ field_label c.ec fp (Some x.ty) n
  | Lambda (ps, b) -> (
      (* only a compiler eta-expansion contracts; a user-written lambda prints as a [fun]
         (contracting it changes when the callee runs and what OCaml generalises) *)
      match if Tast.is_eta_lambda ps then eta_contract c e ps b else None with
      | Some text -> text
      | None ->
          let ls = List.map fst (take (List.length ps) (fst (Infer.spine e.ty))) in
          let ls = ls @ List.init (List.length ps - List.length ls) (fun _ -> Ty.Nolabel) in
          let text = "fun " ^ (if ps = [] then "()" else concat " " (List.map2 (lparam c ~always:false) ls ps)) ^ " -> " ^ expr c b in
          (* an uncontracted compiler eta whose last parameter is optional (its body holds runtime
             checks that name an abstracted parameter) is OCaml's warning 16 shape;
             its type is the partial application's, so the warning is silenced on it *)
          match List.rev ls with
          | Ty.Optional _ :: _ when Tast.is_eta_lambda ps -> sprintf "((%s) [@warning \"-16\"])" text
          | _ -> text)
  | Let (bs, b) ->
      concat "" (List.map (fun (p, x) -> "let " ^ annotated_pat c p x.ty ^ " = " ^ expr c x ^ " in ") bs) ^ let_body c b
  | LetQ { binds; body; _ } ->
      let rec go = function
        | [] -> expr c body
        | (p, x, tgt) :: rest ->
            let x_ty = x.ty in
            let x = match tgt with Some r -> coerce c x r | None -> arg c x in
            let ok_ty = match Ty.repr x_ty with Ty.TCon ({ modpath = []; name = "result" }, [ a; _ ]) -> Some a | _ -> None in
            let param =
              match Option.map (binder_ann c) ok_ty with
              | Some a when a <> "" -> paren (pat c.ec p ^ a)
              | _ -> pat_arg_fun c p
            in
            sprintf "Result.bind %s (fun %s -> %s)" x param (go rest)
      in
      go binds
  | Letrec (fs, b) ->
      "let rec "
      ^ concat " and "
          (List.map
             (fun (n, ps, ls, x) ->
               let ls = ls @ List.init (max 0 (List.length ps - List.length ls)) (fun _ -> Ty.Nolabel) in
               uv c.ec n ^ " " ^ (if ps = [] then "()" else concat " " (List.map2 (lparam c ~always:true) (take (List.length ps) ls) ps)) ^ binder_ann c x.ty ^ " = " ^ expr c x)
             fs)
      ^ " in " ^ let_body c b
  | If (a, b, d) -> "if " ^ expr c a ^ " then " ^ branch c b ^ " else " ^ branch c d
  | Match (s, cls) -> match_ c e s cls
  | Do xs -> begin_ (seq c xs)
  | Coerce (x, r) -> coerce c x r
  | Set (a, b) -> arg c a ^ " := " ^ arg c b
  | Deref x -> "!" ^ (match x.e with Var _ -> expr c x | _ -> paren (expr c x))
  | Ref x -> "ref " ^ arg c x
  | SetField (a, f, b, fp) -> arg c a ^ "." ^ field_label c.ec fp (Some a.ty) f ^ " <- " ^ arg c b
  | Todo m -> "Nl_rt.todo " ^ string_lit (sprintf "%s:%d %s" e.loc.file e.loc.start.line m)
  | Unreachable -> "assert false"
  | Omit ->
      (* an omitted optional exists only as an argument of a canonical App, which drops it;
         anywhere else it is a compiler bug *)
      invalid_arg "Emit.expr: Omit outside a call argument"
  | Assert _ | Assume _ -> "()" (* erased: Instrument turns an assert into a RuntimeCheck under --runtime-checks *)
  | RuntimeCheck (l, p, k) -> paren (sprintf "Nl_rt.check %s %s; %s" (string_lit l) (arg c p) (expr c k))
  | Div (a, b) -> "Nl_rt.div " ^ arg c a ^ " " ^ arg c b
  | Rem (a, b) -> "Nl_rt.rem " ^ arg c a ^ " " ^ arg c b
  | Parallel { pool; binds; body } -> parallel c e pool binds body
  | Unsafe (x, r) ->
      (* the reason survives as a comment; OCaml lexes nested comments,
         string literals and quoted strings ({|..|}, {id|..|id}) inside a comment, so "*)", "(*",
         quotes and every "{" (as "{ ", which no quoted-string opener survives) are escaped *)
      (* a non-atomic operand is parenthesised: a match or let under the comment must not absorb a
         following "; e" or arm, since seq/branch/match_ look only at the node's own head *)
      let r = Str.global_replace (Str.regexp_string "*)") "* )" r in
      let r = Str.global_replace (Str.regexp_string "(*") "( *" r in
      let r = Str.global_replace (Str.regexp_string "{") "{ " r in
      sprintf "(* nl: UNSAFE_SENDABLE: %s *) %s" (String.map (function '"' -> '\'' | ch -> ch) r) (arg c x)

(* 11 §4: (parallel pool (a e1) (b e2) body) is
     let p = pool in let p1 = Nl_rt.Par.async p (fun () -> e1) in let p2 = .. in
     let a = Nl_rt.Par.await p p1 in let b = Nl_rt.Par.await p p2 in body
   with every task started, in source order, before any is awaited, and the pool evaluated once.
   Fresh names follow Anf's tN scheme, skipping every name the node uses (so none is captured). *)
and parallel c (e : expr) pool binds body =
  let used = Anf.names e in
  let counter = ref 0 in
  let rec fresh () =
    incr counter;
    let n = "t" ^ string_of_int !counter in
    if Hashtbl.mem used n then fresh () else n
  in
  let p = fresh () in
  let promises = List.map (fun (n, x) -> (n, x, fresh ())) binds in
  sprintf "let %s = %s in " p (expr c pool)
  ^ concat "" (List.map (fun (_, x, q) -> sprintf "let %s = Nl_rt.Par.async %s (fun () -> %s) in " q p (expr c x)) promises)
  ^ concat "" (List.map (fun (n, _, q) -> sprintf "let %s = Nl_rt.Par.await %s %s in " (uv c.ec n) p q) promises)
  ^ let_body c body

and arg c e = if atomic e then expr c e else paren (expr c e)

(* in a GADT-matching fn ([tv.abs] <> []) every let, let? and letrec binder (a variable, or a pattern as
   a whole) and every match scrutinee carries its final type ([" : T"]), so OCaml never finds it
   ambiguous where an arm fixes it (a binder bound outside the arm); abstract constants print by their
   picked names, anything still free (generalised included) as [_]. "" outside such fns and for a type
   that cannot be written (an open row, which never reaches emission). *)
and binder_ann c t = if c.tv.abs = [] then "" else try " : " ^ ty c.ec c.tv t with Unsupported _ -> ""

(* [let x : T] for a variable, [let (p : T)] for a pattern *)
and annotated_pat c p t =
  match (p, binder_ann c t) with
  | _, "" -> pat c.ec p
  | PVar _, a -> pat c.ec p ^ a
  | _, a -> paren (pat c.ec p ^ a)

and coerce c x r = paren (sprintf "%s :> (_, %s) result" (expr c x) (row c.ec c.tv r))

and pat_arg_fun c p = match p with PVar _ | PWild | PTuple _ | PRecord _ | PAs _ | POr _ -> pat c.ec p | _ -> paren (pat c.ec p)

(* a call's text: [~x:a], [?x:a], nothing for an omitted optional, [~x:e] for [Some e] (11 §5) *)
and call_text c f (pairs : (Ty.lbl * expr) list) =
  let one (l, (a : expr)) =
    match (l, a.e) with
    | Ty.Labelled x, _ -> Some ("~" ^ x ^ ":" ^ arg c a)
    | Optional _, Omit -> None
    | Optional x, Ctor { ml = "Some"; path = []; args = [ v ]; _ } -> Some ("~" ^ x ^ ":" ^ arg c v)
    | Optional x, _ -> Some ("?" ^ x ^ ":" ^ arg c a)
    | Nolabel, _ -> Some (arg c a)
  in
  match List.filter_map one pairs with [] -> head c f | xs -> head c f ^ " " ^ concat " " xs

(* a call's head: a Var as [var_text] spells it (a (catch) or (paid n) head is wrapped by [app], never
   eta-expanded), anything else as an argument *)
and head c (f : expr) =
  match f.e with Var { ml; path; pure; nli; _ } -> var_text ~user:(user_var ~path ~nli ~pure) c.ec path ml pure | _ -> arg c f

(* the labels of [f]'s parameters, one per argument *)
and arg_labels (f : expr) args =
  let ls = List.map fst (fst (Infer.spine f.ty)) in
  List.mapi (fun i _ -> match List.nth_opt ls i with Some l -> l | None -> Ty.Nolabel) args

(* a lambda or letrec parameter (11 §5): [x], [~x], [?x], [~x:x'], [()]; annotated [(x : T)],
   [~(x : T)] when it is an arrow with an optional component (so OCaml erases the optional as nl
   did) or, in a GADT-matching fn ([always]), whenever [binder_ann] does *)
and lparam c ~always lbl (n, t) =
  if n = "()" then "()"
  else
    let nm = uv c.ec n in
    let t = match (lbl, Ty.repr t) with Ty.Optional _, Ty.TCon ({ modpath = []; name = "option" }, [ p ]) -> p | _ -> t in
    let ann =
      if has_optional_arrow t then (try Some (ty c.ec c.tv t) with Unsupported _ -> None)
      else if always then (match binder_ann c t with "" -> None | a -> Some (String.sub a 3 (String.length a - 3)))
      else None
    in
    let spell sigil x =
      match ann with
      | Some a ->
          let a = if sigil = "?" then paren a ^ " option" else a in
          if nm = x then sprintf "%s(%s : %s)" sigil x a else sprintf "%s%s:(%s : %s)" sigil x nm a
      | None -> if nm = x then sigil ^ x else sprintf "%s%s:%s" sigil x nm
    in
    match lbl with
    | Ty.Nolabel -> ( match ann with Some a -> paren (nm ^ " : " ^ a) | None -> nm)
    | Labelled x -> spell "~" x
    | Optional x -> spell "?" x

(* [fun ~x ?o z -> f ~x ?o a z] is [f a] *)
and eta_contract c (e : expr) ps (b : expr) : string option =
  match b.e with
  | App (f, _) when wrapped_of f <> None -> None (* contracting would drop the (catch) or (paid n) wrapping *)
  | App (({ e = Var { ml = fml; path = _; _ }; _ } as f), args) when ps <> [] -> (
      let names = List.map fst ps in
      let ls = List.map fst (take (List.length ps) (fst (Infer.spine e.ty))) in
      let cl = arg_labels f args in
      let labelled = List.exists (fun l -> l <> Ty.Nolabel) (ls @ cl) in
      let is_param (a : expr) = match a.e with Var { ml; path = []; _ } -> List.mem ml names | _ -> false in
      let rec atom (a : expr) =
        match a.e with
        | Lit _ | Omit -> true
        | Var _ -> not (is_param a)
        | Ctor { ml = "Some"; path = []; args = [ v ]; _ } -> atom v
        | _ -> false
      in
      let idx = List.mapi (fun i a -> (i, a)) args in
      let positions =
        List.map
          (fun n -> List.filter_map (fun (i, (a : expr)) -> match a.e with Var { ml; path = []; _ } when ml = n -> Some i | _ -> None) idx)
          names
      in
      let single = List.for_all (fun p -> List.length p = 1) positions in
      if (not labelled) || List.length ls <> List.length ps || List.mem fml names || not single then None
      else
        let pos = List.map List.hd positions in
        let rec increasing = function a :: (b :: _ as r) -> a < b && increasing r | _ -> true in
        let same_label = List.for_all2 (fun l i -> l = List.nth cl i) ls pos in
        let others_atoms = List.for_all (fun (i, a) -> List.mem i pos || atom a) idx in
        let removed i = List.mem i pos in
        let kept_positional_after i = List.exists (fun (j, _) -> j > i && (not (removed j)) && List.nth cl j = Ty.Nolabel) idx in
        let positional_removed = List.filter (fun i -> List.nth cl i = Ty.Nolabel) pos in
        (* removed positionals are a suffix of the positional arguments *)
        let suffix =
          match positional_removed with
          | [] -> true
          | i0 :: _ -> List.for_all (fun (j, _) -> j < i0 || List.nth cl j <> Ty.Nolabel || removed j) idx
        in
        (* the optionals keep the erasure nl gave them: an omitted one needs a kept positional after it, a removed one must have none *)
        let erasure =
          List.for_all
            (fun (i, (a : expr)) ->
              match (List.nth cl i, a.e) with
              | Ty.Optional _, Omit -> kept_positional_after i
              | Ty.Optional _, _ when removed i -> not (kept_positional_after i)
              | _ -> true)
            idx
        in
        if increasing pos && same_label && others_atoms && suffix && erasure then
          Some (call_text c f (List.filter_map (fun (i, a) -> if removed i then None else Some (List.nth cl i, a)) idx))
        else None)
  | _ -> None

(* an [Optional] arrow occurs anywhere in [t] (through constructors, tuples, rows and arrows) *)
and has_optional_arrow t =
  match Ty.repr t with
  | Ty.TArrow (l, a, b) -> (match l with Ty.Optional _ -> true | _ -> false) || has_optional_arrow a || has_optional_arrow b
  | TCon (_, args) | TTuple args -> List.exists has_optional_arrow args
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> has_optional_arrow p | None -> false) (Ty.view_row r).tags
  | TVar _ -> false

(* a (catch) .nli value. A call that fills its declared arrow prints wrapped,
   [(match M.f a b with v -> Some v | exception _ -> None)] ([Ok v] / [Error (Printexc.to_string e)]
   for (catch string)); any other use, first-class or partially applied, is eta-expanded by
   [catch_eta], so the wrapped shape is always a full application. A (paid n) .nli value likewise, its
   full application [(M.f ~quota:q a b)] printed [(match Nl_rt.Quota.spend q n with Nl_rt.Quota.Spent ->
   <the shim on a b, catch-wrapped under (catch string)> | Nl_rt.Quota.Exhausted -> Error "quota
   exhausted: M.f")]: the shim never sees the quota. [wrapped_of] is the one predicate every site keys on
   (this, the bare [Var], [eta_contract]); [`Paid] carries the nl qualified name as imported, n and the
   (catch) kind. *)
and wrapped_of (f : expr) : [ `Catch of Nli.catch_kind | `Paid of string * int * Nli.catch_kind option ] option =
  match f.e with
  | Var { nli = Some vi; _ } -> (
      match Env.paid_of vi with
      | Some n -> Some (`Paid ((if vi.vpath = [] then vi.ml_name else String.concat "." vi.vpath), n, Env.catch_kind vi))
      | None -> Option.map (fun k -> `Catch k) (Env.catch_kind vi))
  | _ -> None

(* a typed row prints one exact arm per spec and never a wildcard, so an abort, overflow, out-of-memory
   or cancellation propagates. A table tag prints its Catch_table pattern (Stdlib names qualified, an
   [as] binding parenthesised) and builds its payload; a path tag [(T "M.E")] prints [M.E (x1, .., xn)]
   and builds [`T (x1, .., xn)] from the written row's payload count. The Eio sub-pattern arms come
   before [Io], whatever the written order. The closed annotation [(_, [ .. ]) result] (the row printed
   by [row]) is always printed: the inline match would otherwise infer an open [> ..] row. [f] is the
   wrapped head, whose type gives the row. *)
and catch_text c (f : expr) k call =
  match k with
  | `Opt -> sprintf "(match %s with v -> Some v | exception _ -> None)" call
  | `Str -> sprintf "(match %s with v -> Ok v | exception e -> Error (Printexc.to_string e))" call
  | `Row specs ->
      let err =
        match Ty.repr (snd (Infer.spine f.ty)) with
        | TCon ({ modpath = []; name = "result" }, [ _; e ]) -> e
        | _ -> unsupported "a typed catch row whose value does not return a result"
      in
      let tags = match Ty.repr err with TRow r -> (Ty.view_row r).tags | _ -> unsupported "a typed catch row whose error is not a row" in
      let arity t =
        match List.assoc_opt t tags with
        | Some (Some p) -> ( match Ty.repr p with Ty.TTuple (_ :: _ :: _ as ts) -> List.length ts | _ -> 1)
        | _ -> 0
      in
      (* a build is printed as is when it is an identifier or one parenthesised group (its first [(] closes
         at its last character), else parenthesised *)
      let wrap b =
        let n = String.length b in
        let ident = n > 0 && String.for_all (fun ch -> Rt_inline.is_ident_char ch || ch = '.') b in
        let rec closes_at i d =
          if i >= n then -1
          else match b.[i] with
            | '(' -> closes_at (i + 1) (d + 1)
            | ')' -> if d = 1 then i else closes_at (i + 1) (d - 1)
            | _ -> closes_at (i + 1) d
        in
        if ident || (n > 0 && b.[0] = '(' && closes_at 0 0 = n - 1) then b else paren b
      in
      let arm (t, path, _) =
        match path with
        | None -> (
            match Catch_table.find t with
            | Some e ->
                let built = match e.build with None -> row_tag t | Some b -> paren (row_tag t ^ " " ^ wrap b) in
                sprintf "| exception %s -> Error %s" e.pattern built
            | None -> unsupported ("catch row tag " ^ t ^ " is not a known exception"))
        | Some p ->
            let xs = List.init (arity t) (fun i -> "x" ^ string_of_int (i + 1)) in
            let args = match xs with [] -> "" | [ x ] -> " " ^ x | xs -> " (" ^ concat ", " xs ^ ")" in
            let built = if xs = [] then row_tag t else paren (row_tag t ^ args) in
            sprintf "| exception %s%s -> Error %s" p args built
      in
      let is_io (t, p, _) = p = None && t = "Io" in
      let specs = List.filter (fun s -> not (is_io s)) specs @ List.filter is_io specs in
      sprintf "(match %s with v -> Ok v %s : (_, %s) result)" call (concat " " (List.map arm specs)) (ty c.ec c.tv err)

and app c (e : expr) f args =
  match wrapped_of f with
  | None -> plain_app c f args
  | Some w when List.length args >= List.length (fst (Infer.spine f.ty)) -> (
      (* only the callee runs inside the scrutinee; a non-trivial argument is bound before the match, in
         order, so an abort, stack overflow or cancellation raised while computing it propagates. So the
         arguments, the quota included, are evaluated before the charge *)
      match catch_bind_args e args with
      | [], _ -> (
          match (w, args, Ty.repr f.ty) with
          | `Catch k, _, _ -> catch_text c f k (plain_app c f args)
          | `Paid (name, n, k), q :: rest, Ty.TArrow (Ty.Labelled "quota", _, shim_ty) ->
              (* the shim is applied to the arguments after [~quota], at the arrow after it *)
              let call = plain_app c { f with ty = shim_ty } rest in
              let call = match k with Some k -> catch_text c f k call | None -> call in
              sprintf "(match Nl_rt.Quota.spend %s %d with Nl_rt.Quota.Spent -> %s | Nl_rt.Quota.Exhausted -> Error %S)" (arg c q) n call
                ("quota exhausted: " ^ name)
          | `Paid _, _, _ -> unsupported "a (paid n) value whose type does not begin with ~quota")
      | binds, (_, supplied) -> paren (expr c { e with e = Let (binds, { e with e = App (f, supplied) }) }))
  | Some _ -> catch_eta c e f args

(* fresh names for [catch_eta] / [catch_bind_args]: none occurs in [e] (so none captures) *)
and catch_fresh (e : expr) =
  let used = Anf.names e in
  fun base ->
    let taken n = Hashtbl.mem used n || Hashtbl.mem used (Tast.eta_param n) in
    let rec go k = let n = base ^ string_of_int k in if taken n then go (k + 1) else n in
    let n = if base <> "arg" && not (taken base) then base else go 1 in
    Hashtbl.replace used n ();
    n

and catch_var (e : expr) nm t = { e with e = Var { ml = nm; path = []; pure = false; def = None; nli = None; lemma = false }; ty = t }

(* each non-trivial argument of [args] bound to a fresh name, in order: the bindings, and the fresh
   name generator with the arguments as supplied (trivial ones unchanged, the rest as their names) *)
and catch_bind_args (e : expr) args =
  let fresh = catch_fresh e in
  let binds = ref [] in
  let supplied =
    List.map
      (fun (a : expr) ->
        if Anf.trivial a then a
        else
          let nm = fresh "arg" in
          binds := (PVar nm, a) :: !binds;
          catch_var e nm a.ty)
      args
  in
  (List.rev !binds, (fresh, supplied))

(* [f] (a (catch) or (paid n) value) applied to the prefix [args] of its declared arrow, as a compiler eta
   lambda (Tast.eta_param) over the rest of the arrow around the full, wrapped
   call; its labels print [~l:x] / [?l:x] ([lparam]). A non-trivial supplied argument is bound
   before the lambda, in order, so it is evaluated once, where OCaml's partial application
   evaluates it. The fresh names occur nowhere in [e], so none captures. *)
and catch_eta c (e : expr) (f : expr) args =
  let ps, res = Infer.spine f.ty in
  let rest = List.filteri (fun j _ -> j >= List.length args) ps in
  let binds, (fresh, supplied) = catch_bind_args e args in
  let var = catch_var e in
  let params =
    List.map
      (fun (l, pt) ->
        let nm = Tast.eta_param (fresh (match l with Ty.Labelled x | Ty.Optional x -> x | Ty.Nolabel -> "arg")) in
        (nm, match l with Ty.Optional _ -> Ty.option_ pt | _ -> pt))
      rest
  in
  let call = { e with e = App (f, supplied @ List.map (fun (nm, t) -> var nm t) params); ty = res } in
  let lam = { e with e = Lambda (params, call); ty = Ty.larrows rest res } in
  let whole = match binds with [] -> lam | bs -> { lam with e = Let (bs, lam) } in
  paren (expr c whole)

and plain_app c f args =
  let generic () = if args = [] then head c f ^ " ()" else head c f ^ " " ^ concat " " (List.map (arg c) args) in
  match f.e with
  | _ when List.exists (fun (l, _) -> l <> Ty.Nolabel) (fst (Infer.spine f.ty)) && args <> [] ->
      (* a canonical [App] holds its arguments in the callee's parameter order, read against the labels
         of the head's arrow type *)
      call_text c f (List.combine (arg_labels f args) args)
  | Var { ml; path = []; pure; _ } when is_prelude [] ml pure -> (
      match (ml, args) with
      | ("and" | "or"), _ :: _ :: _ -> concat (if ml = "and" then " && " else " || ") (List.map (arg c) args)
      | "not", [ a ] -> "not " ^ arg c a
      | "neg", [ a ] -> "-" ^ arg c a
      | "negf", [ a ] -> "-." ^ arg c a
      | "=>", [ a; b ] -> sprintf "(not %s) || %s" (arg c a) (arg c b)
      | op, [ a; b ] when List.mem_assoc op binops -> sprintf "%s %s %s" (arg c a) (List.assoc op binops) (arg c b)
      | _ -> generic ())
  | _ -> generic ()

and let_body c b = match b.e with Match _ -> begin_ (expr c b) | _ -> expr c b

and branch c b =
  match b.e with
  | Let _ | Letrec _ | Match _ | Parallel _ -> begin_ (expr c b)
  | Lambda _ -> paren (expr c b)
  | _ -> expr c b

and seq c xs =
  let n = List.length xs in
  concat "; "
    (List.mapi
       (fun i (x : expr) ->
         if i = n - 1 then expr c x
         else match x.e with Match _ -> begin_ (expr c x) | Let _ | Letrec _ | Lambda _ | Parallel _ -> paren (expr c x) | _ -> expr c x)
       xs)

and match_ c (e : expr) s cls =
  let scrut = match s.e with Match _ | Let _ | Letrec _ | Lambda _ | If _ | Parallel _ -> paren (expr c s) | _ -> expr c s in
  let payloads =
    match Ty.repr s.ty with
    | Ty.TCon ({ modpath = []; name = "result" }, [ _; er ]) -> (
        match Ty.repr er with Ty.TRow r -> (Ty.view_row r).tags | _ -> [])
    | _ -> []
  in
  let clause (cl : clause) =
    let ps =
      match (cl.remaining_row, cl.pat) with
      | None, p when cl.split_or -> List.map (pat c.ec) (or_alternatives p)
      | None, p -> [ pat c.ec p ]
      | Some [], _ -> [] (* nothing remains: the arm is omitted (11 §1.2) *)
      | Some tags, PCtor ("Error", [ PVar v ], false, _, _) ->
          let tag t = match List.assoc_opt t payloads with Some (Some _) -> row_tag t ^ " _" | _ -> row_tag t in
          [ sprintf "Error ((%s) as %s)" (concat " | " (List.map tag (List.sort String.compare tags))) (uv c.ec v) ]
      | Some _, p -> [ pat c.ec p ]
    in
    List.map
      (fun p ->
        let guard = match cl.guard with Some g -> " when " ^ expr c g | None -> "" in
        let body = match cl.body.e with Match _ -> begin_ (expr c cl.body) | Lambda _ -> paren (expr c cl.body) | _ -> expr c cl.body in
        "| " ^ p ^ guard ^ " -> " ^ body)
      ps
  in
  (* a match whose scrutinee is a GADT (of the file, a module, a sealed module or a functor
     parameter's signature) carries its type, so OCaml's GADT typing has the expected type and never
     reports an ambiguous one; the scrutinee carries its own type too: a lambda's or letrec's
     parameter annotation does not reach OCaml *)
  let gadt = (c.ec.gadt_defs <> [] || c.ec.gadt_heads <> []) && is_gadt c.ec s.ty in
  let scrut =
    if gadt then paren (expr c s ^ " : " ^ ty c.ec c.tv s.ty)
    else match binder_ann c s.ty with "" -> scrut | a -> paren (expr c s ^ a)
  in
  let m = "match " ^ scrut ^ " with " ^ concat " " (List.concat_map clause cls) in
  if gadt then paren (m ^ " : " ^ ty c.ec c.tv e.ty) else m

and is_gadt ec t =
  match Ty.repr t with
  | Ty.TCon (p, _) when not (Ty.is_abstract p) ->
      let k = concat "." (p.modpath @ [ p.name ]) in
      List.mem_assoc k ec.gadt_defs || List.mem k ec.gadt_heads
  | _ -> false

(* A whole function body: a [do] is a bare sequence. *)
let body_text c (b : expr) = match b.e with Do xs -> seq c xs | _ -> expr c b

(* ---------- top-level items ---------- *)

let fn_text ec ~kw (f : fn) =
  let ptys = List.map snd f.params in
  (* the payload [T] of an optional parameter's [(option T)] *)
  let payload t = match Ty.repr t with Ty.TCon ({ modpath = []; name = "option" }, [ p ]) -> p | _ -> t in
  (* the arrow's component types: an optional's is its payload *)
  let arrow_tys = List.map2 (fun t l -> match l with POptional (_, None) -> payload t | _ -> t) ptys f.labels in
  let arrow_lbls = List.map (function PNone -> Ty.Nolabel | PLabelled x -> Ty.Labelled x | POptional (x, _) -> Ty.Optional x) f.labels in
  (* a GADT-matching fn always takes the locally abstract form, recursive or not *)
  let poly = f.abstracts <> [] || (f.recursive && (tvars_of ec ~quote:true (ptys @ [ f.ret ])).cells <> []) in
  let tv = tvars_of ~abstracts:f.abstracts ec ~quote:(not poly) (ptys @ [ f.ret ]) in
  let c = { ec; fname = f.name; tv } in
  let body = body_text c (Anf.normalize f.body) in
  (* 11 §5: [~(x : T)], [?(x : T)], [?(x : T = d)]; [~x:(x' : T)] etc. when OCaml spells the
     parameter [x'] (a renamed or marked binder); the anonymous unit parameter is [()] *)
  let param (n, t) l =
    if n = "()" then "()"
    else
      let nm = uv ec n in
      let spell sigil x t extra =
        if nm = x then sprintf "%s(%s : %s%s)" sigil x (ty ec tv t) extra else sprintf "%s%s:(%s : %s%s)" sigil x nm (ty ec tv t) extra
      in
      match l with
      | PNone -> sprintf "(%s : %s)" nm (ty ec tv t)
      | PLabelled x -> spell "~" x t ""
      | POptional (x, None) -> spell "?" x t "" (* OCaml binds [?(x : T option)] to the option itself *)
      | POptional (x, Some d) -> spell "?" x t (" = " ^ expr c d)
  in
  let params = if f.params = [] then "()" else concat " " (List.map2 param f.params f.labels) in
  let head =
    if poly then
      let arrow = Ty.larrows (if ptys = [] then [ (Ty.Nolabel, Ty.unit_) ] else List.combine arrow_lbls arrow_tys) f.ret in
      sprintf "%s : type %s. %s = fun %s ->" (uv ec f.name) (concat " " (List.map snd tv.abs @ List.map snd tv.cells)) (ty ec tv arrow) params
    else sprintf "%s %s : %s =" (uv ec f.name) params (ty ec tv f.ret)
  in
  kw ^ " " ^ head ^ " " ^ body

let sig_type_params ec n ar =
  match List.assoc_opt n ec.decl_params with
  | Some ps when List.length ps = ar -> ps
  | _ -> List.init ar Ty.var_name

let sig_item ec = function
  | SigVal (n, (s : Ty.scheme), _) ->
      let tv = tvars_of ec ~quote:true [ s.body ] in
      sprintf "val %s : %s" (uv ec n) (ty ec tv s.body)
  | SigType (n, ar, def, a, _) ->
      let params = sig_type_params ec n ar in
      "type " ^ (match def with Some d -> decl_params params d | None -> type_params params) ^ Mlname.value n
      ^ (match def with Some d -> (if a.tprivate then " = private " else " = ") ^ tydef ec ~tpath:(concat "." (ec.cur_path @ [ n ]), n) ~params d | None -> "")
  | SigMeasure _ | SigInvariant _ -> invalid_arg "Emit.sig_item: use Tast.visible_sig"

let sig_items ec items = concat "\n\n" (List.map (sig_item ec) (visible_sig items))

(* 11 addenda: the values of module [mpath] its macros use from outside although [items] (its
   signature) hides them, as [val] lines after the signature's own items, sorted by name. Their
   types print in the module's own scope; one that mentions a type the signature hides would make
   the signature ill-formed, so it is unsupported. *)
let macro_internal_items ec mpath items =
  let items = visible_sig items in
  let shown = List.filter_map (function SigVal (n, _, _) -> Some n | _ -> None) items in
  let types = List.filter_map (function SigType (n, _, _, _, _) -> Some n | _ -> None) items in
  let rec is_prefix p q = match (p, q) with [], _ -> true | x :: p', y :: q' -> x = y && is_prefix p' q' | _ -> false in
  (* unique by (path, name) already (Modules.infer_file) *)
  let names = List.filter_map (fun (p, n, s) -> if p = mpath && not (List.mem n shown) then Some (n, s) else None) ec.macro_internal in
  let line (n, (s : Ty.scheme)) =
    let rec check t =
      match Ty.repr t with
      | Ty.TCon ({ modpath; name }, args) ->
          (* builtin and prelude types (modpath [] but not declared by the file, or a prelude module)
             are never hidden *)
          let user_type = match modpath with [] -> List.mem name ec.type_names | m :: _ -> List.mem m ec.user_mods in
          if user_type && is_prefix mpath modpath && not (modpath = mpath && List.mem name types) then
            unsupported (sprintf "macro-internal value %s has a type the signature hides" n);
          List.iter check args
      | TTuple a -> List.iter check a
      | TArrow (_, a, b) -> check a; check b
      | TRow r -> List.iter (fun (_, p) -> Option.iter check p) (Ty.view_row r).tags
      | TVar _ -> ()
    in
    check s.body;
    let ec = { ec with cur_path = mpath } in
    let tv = tvars_of ec ~quote:true [ s.body ] in
    sprintf "val %s : %s (* macro-internal *)" (uv ec n) (ty ec tv s.body)
  in
  List.map line (List.sort (fun (a, _) (b, _) -> compare a b) names)

(* A signature's items followed by the macro-internal values of module [mpath]. *)
let sig_with_internal ec mpath items = concat "\n\n" (sig_items ec items :: macro_internal_items ec mpath items)


(* Where to report an [Unsupported] raised while printing a top-level item. *)
let site (t : top) =
  let parent (e : expr) = (e.loc, match List.rev e.path with _ :: r -> List.rev r | [] -> []) in
  match t with
  | TFn (f :: _) -> Some (parent f.body)
  | TMeasure f -> Some (parent f.body)
  | TPred { body; _ } | TQualifier { body; _ } | TInvariant { body; _ } -> Some (parent body)
  | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) | TProperty { body; _ } -> Some (parent body)
  | TType (d :: _) -> Some (d.tname.loc, [])
  | TModule { site; _ } | TModuleApp { site; _ } | TFunctor { site; _ } | TSig { site; _ } | TOpen (_, site) -> Some site
  | _ -> None

(* The OCaml function rendering a failing property argument (05 §2); [Sexp_of.opaque] adds the
   "<opaque:..>" wrapper itself. *)
let rec printer_text ~ec (p : Printer.t) : string =
  (* relative to the module being printed, as [ty] writes types: inside M, M's own printers are unqualified *)
  let user path name =
    let path = common_strip path ec.cur_path in
    qualify ec path (if path = [] then uv ec name else Mlname.value name)
  in
  let app f args = paren (concat " " (f :: List.map (printer_text ~ec) args)) in
  match p with
  | Int -> "Nl_rt.Sexp_of.int"
  | Float -> "Nl_rt.Sexp_of.float"
  | String -> "Nl_rt.Sexp_of.string"
  | Char -> "Nl_rt.Sexp_of.char"
  | Bool -> "Nl_rt.Sexp_of.bool"
  | Unit -> "Nl_rt.Sexp_of.unit"
  | List a -> app "Nl_rt.Sexp_of.list" [ a ]
  | Option a -> app "Nl_rt.Sexp_of.option" [ a ]
  | Result (a, e) -> app "Nl_rt.Sexp_of.result" [ a; e ]
  | Tuple ps ->
      let ys = List.mapi (fun i _ -> sprintf "y%d" i) ps in
      sprintf "(fun (%s) -> Nl_rt.Sexp_of.tuple [ %s ])" (concat ", " ys)
        (concat "; " (List.map2 (fun p y -> printer_text ~ec p ^ " " ^ y) ps ys))
  | Sexp (path, t, args) -> app (user path (t ^ "-to-sexp")) args
  | Show (path, t, args) ->
      (* the string from show-T becomes the atom itself; its Format-printer arguments come from [pp_text] *)
      paren ("Nl_rt.Sexp_of.of_show " ^ paren (concat " " (user path ("show-" ^ t) :: List.map (pp_text ~ec) args)))
  | Identity -> "(fun s -> s)"
  | Opaque txt -> sprintf "(Nl_rt.Sexp_of.opaque %S)" txt

(* The OCaml Format printer ([Format.formatter -> 'a -> unit]) for an argument of a derived [show-T]/[pp-T]
   (08 §3.3). Base types and nested derived types print directly, with the text show-T pins; the rest
   fall back to the Sexp printer rendered through [Pp.of_sexp]. *)
and pp_text ~ec (p : Printer.t) : string =
  match p with
  | Int -> "Nl_rt.Pp.int"
  | Float -> "Nl_rt.Pp.float"
  | String -> "Nl_rt.Pp.string"
  | Char -> "Nl_rt.Pp.char"
  | Bool -> "Nl_rt.Pp.bool"
  | Unit -> "Nl_rt.Pp.unit"
  | Show (path, t, args) ->
      let path = common_strip path ec.cur_path in
      let name = qualify ec path (if path = [] then uv ec ("pp-" ^ t) else Mlname.value ("pp-" ^ t)) in
      if args = [] then name else paren (concat " " (name :: List.map (pp_text ~ec) args))
  | _ -> paren ("Nl_rt.Pp.of_sexp " ^ printer_text ~ec p)

let rec top ec (t : top) : string option =
  match t with
  | TMeasure f -> top ec (TFn [ f ])
  | TPred _ | TQualifier _ | TInvariant _ -> None
  | TFn fs ->
      let kw0 = if List.exists (fun (f : fn) -> f.recursive) fs then "let rec" else "let" in
      Some (concat "\n\n" (List.mapi (fun i f -> fn_text ec ~kw:(if i = 0 then kw0 else "and") f) fs))
  | TVal { name; ty = vty; body; _ } ->
      let tv = tvars_of ec ~quote:true [ vty ] in
      let c = { ec; fname = name; tv } in
      Some (sprintf "let %s : %s = %s" (uv ec name) (ty ec tv vty) (body_text c (Anf.normalize body)))
  | TType ds -> Some (type_decls ec ds)
  | TModule { name; sg; body; _ } ->
      let sg =
        match sg with Some items -> " : sig " ^ sig_with_internal ec (ec.cur_path @ [ name ]) items ^ " end" | None -> ""
      in
      Some (sprintf "module %s%s = struct %s end" (Mlname.user_module name) sg (in_module ec name body))
  | TModuleApp { name; functor_ = fp, fname; arg = ap, an; _ } ->
      Some (sprintf "module %s = %s (%s)" (Mlname.user_module name) (qualify ec fp (mod_seg ec fname)) (qualify ec ap (mod_seg ec an)))
  | TFunctor { name; params; sg; body; _ } ->
      let param (x, signame, items) =
        sprintf "(%s : %s)" (Mlname.modname x)
          (match signame with
          | Some s -> concat "." (List.map Mlname.modname (String.split_on_char '.' s))
          | None -> "sig " ^ sig_items ec items ^ " end")
      in
      let sg = match sg with Some items -> " : sig " ^ sig_items ec items ^ " end" | None -> "" in
      Some
        (sprintf "module %s %s%s = struct %s end" (Mlname.user_module name) (concat " " (List.map param params)) sg
           (in_module ec name body))
  | TSig { name; items; _ } -> Some (sprintf "module type %s = sig %s end" (Mlname.modname name) (sig_items ec items))
  | TOpen ((m :: _ as path), _) when (not (List.mem m ec.user_mods)) && find_mod (Env.prelude ()) path <> None ->
      (* a prelude (.nli) module: every reference is already spelled in full by its shim or OCaml
         path, and the module may not exist in OCaml (Sexp, Gen, Hash); nothing is emitted (11 §1.1) *)
      None
  | TOpen (path, _) -> Some ("open " ^ concat "." (List.map (mod_seg ec) path))
  | TTest (n, body) ->
      (* 11 §1.1: a registration; nl test runs it *)
      let c = { ec; fname = "test"; tv = tvars_of ec ~quote:true [ body.ty ] } in
      Some (sprintf "let () = Nl_rt.Test.add_unit %S (fun () -> %s)" n (body_text c (Anf.normalize body)))
  | TTestIo (n, body) ->
      (* 11 §1.1: the body is [(-> Eio.env bool)]; nl test runs the registration under an Eio loop *)
      let c = { ec; fname = "test"; tv = tvars_of ec ~quote:true [ body.ty ] } in
      Some (sprintf "let () = Nl_rt.Test.add_unit %S (fun () -> Eio_main.run (fun env -> %s env))" n (arg c (Anf.normalize body)))
  | TProperty { name = n; binds; body; printers } ->
      let c = { ec; fname = "property"; tv = tvars_of ec ~quote:true (body.ty :: List.map (fun (_, (g : expr)) -> g.ty) binds) } in
      let xs = List.map (fun (x, _) -> uv ec x) binds in
      let gens = List.map (fun (_, g) -> arg c (Anf.normalize g)) binds in
      (* right-nested: pairs for the generators, tuples for the pattern *)
      let rec nest pair = function [ x ] -> x | x :: r -> pair x (nest pair r) | [] -> "()" in
      let gen = nest (fun a b -> sprintf "(QCheck2.Gen.pair %s %s)" a b) gens in
      let pat = nest (fun a b -> sprintf "(%s, %s)" a b) xs in
      let shown =
        match (xs, printers) with
        | [ x ], [ p ] -> printer_text ~ec p ^ " " ^ x
        | _ -> sprintf "Nl_rt.Sexp_of.tuple [ %s ]" (concat "; " (List.map2 (fun p x -> printer_text ~ec p ^ " " ^ x) printers xs))
      in
      Some
        (sprintf "let () = Nl_rt.Test.add_property %S %s (fun %s -> %s) (fun %s -> %s)" n gen pat shown pat
           (body_text c (Anf.normalize body)))

and in_module ec name body =
  tops { ec with cur_path = ec.cur_path @ [ name ] } body

(* an item inside a module reports at its own site, not at the enclosing module's *)
and tops ec ts =
  let scope = ref ec in
  concat "\n\n"
    (List.filter_map
       (fun t ->
         scope := enter !scope t;
         let ec = !scope in
         try top ec t
         with Unsupported (msg, loc, _) when loc = Loc.dummy && site t <> None ->
           let l, p = Option.get (site t) in
           raise (Unsupported (msg, l, p)))
       ts)

