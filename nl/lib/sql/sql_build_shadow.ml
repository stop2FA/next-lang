(* The expansion of a (sql-queries ..) form names prelude modules, prelude values, constructors and types
   (Mssql, Sql, Outcome, List, +, Some, int ..) and the policy's staff or minted TYPE (Staff.email,
   Acct.id) by unqualified spellings, and nl has no spelling that a top-level (open ..) or a definition
   of the file cannot re-bind. So each generated top-level item is judged where the type checker meets
   it, in the environment it is checked in (Infer_top.gen_hook): every name it references that the item
   does not define or bind itself must resolve to what the expansion means by it, the prelude's (or, for
   a module the prelude lacks, the file's own root module of that name). A name that resolves elsewhere
   is sql/build-shadowed at the form; the staff/minted TYPE's module resolving elsewhere is the TYPE
   premise's sql/policy-principal-type at the (principal ..) clause (the mint the policy names is not the
   type the built items carry). The set of names is read from the generated forms themselves, never kept
   by hand. *)

let is_upper c = c >= 'A' && c <= 'Z'
let uniq l = List.sort_uniq compare l

(* the names an item's forms define: type, fn, val and module names, record fields and constructors *)
let defined (s : Sexp.t) =
  let acc = ref [] in
  let add (x : Sexp.t) = Option.iter (fun n -> acc := n :: !acc) (Sexp.ident_name x) in
  let rec go (s : Sexp.t) =
    (match s.node with
    | List (Paren, h :: n :: _) when (match Sexp.ident_name h with Some ("type" | "fn" | "val" | "module") -> true | _ -> false) -> add n
    | List (Paren, h :: fs) when Sexp.ident_name h = Some "record" -> List.iter (fun (f : Sexp.t) -> match f.node with List (Paren, n :: _) -> add n | _ -> ()) fs
    | List (Paren, h :: cs) when Sexp.ident_name h = Some "|" -> List.iter (fun (c : Sexp.t) -> match c.node with Atom _ -> add c | List (Paren, n :: _) -> add n | _ -> ()) cs
    | _ -> ());
    match s.node with List (_, l) -> List.iter go l | Atom _ -> ()
  in
  go s;
  uniq !acc

(* the names an item's forms reference: the head module of every qualified name, and every unqualified identifier *)
let refs (s : Sexp.t) =
  let mods = ref [] and unq = ref [] in
  let rec go (s : Sexp.t) =
    match s.node with
    | Atom (Ident, a) -> (
        match String.split_on_char '.' a with
        | [ x ] -> unq := x :: !unq
        | m :: _ :: _ when m <> "" && is_upper m.[0] -> mods := m :: !mods
        | _ -> ())
    | Atom _ -> ()
    | List (_, l) -> List.iter go l
  in
  go s;
  (uniq !mods, uniq !unq)

(* the namespace a shadowed name is in, for the message *)
let ns_word = function "m" -> "module" | "v" -> "value" | "t" -> "type" | _ -> "constructor"

(* every top-level (open P) of the source before the form at [here]: its path and site *)
let opens_before (tops : Sexp.top list) here =
  List.concat
    (List.mapi
       (fun i (t : Sexp.top) ->
         match t.form.node with
         | List (Paren, [ h; { node = Atom (Ident, p); _ } ]) when i < here && Sexp.ident_name h = Some "open" -> [ (String.split_on_char '.' p, t.form.span) ]
         | _ -> [])
       tops)

(* the shadowed names of one generated item, checked in [env] (the file's root scope at the item): (namespace, name) *)
let shadowed (env : Env.t) (t : Ast.top) (item : Sexp.t) =
  let pre = env.prelude_env and root = env.cur in
  let defs = defined item in
  let binders = List.map (fun (i : Ast.ident) -> i.name) (Ast.binders [ t ]) in
  let mods, unq = refs item in
  let bad_mod m =
    if List.mem m defs then None
    else
      let expected = match Hashtbl.find_opt pre.modules m with Some x -> Some x | None -> Hashtbl.find_opt root.modules m in
      match expected with
      | None -> None
      | Some x -> ( match Env.lookup_module env [ m ] with Some y when y == x -> None | _ -> Some ("m", m))
  in
  let bad_unq n =
    if List.mem n defs || List.mem n binders then []
    else
      let probe ns get = match get pre with None -> None | Some x -> ( match Env.lookup_in env ns n [] get with Some y when y == x -> None | _ -> Some (ns, n)) in
      List.filter_map Fun.id
        [ probe "v" (fun (m : Env.modenv) -> Hashtbl.find_opt m.values n);
          probe "t" (fun (m : Env.modenv) -> Hashtbl.find_opt m.types n);
          probe "c" (fun (m : Env.modenv) -> Hashtbl.find_opt m.ctors n) ]
  in
  List.filter_map bad_mod mods @ List.concat_map bad_unq unq

(* what binds [n] of namespace [ns] at the form: the latest (open ..) above it whose module defines it, else the file *)
let bound_by (env : Env.t) opens (ns, n) =
  let defines (m : Env.modenv) =
    match ns with
    | "m" -> Hashtbl.mem m.modules n
    | "v" -> Hashtbl.mem m.values n
    | "t" -> Hashtbl.mem m.types n
    | _ -> Hashtbl.mem m.ctors n
  in
  match List.find_opt (fun (p, _) -> match Env.lookup_module env p with Some m -> defines m | None -> false) (List.rev opens) with
  | Some (p, (sp : Loc.span)) -> Printf.sprintf "(open %s) at %d:%d" (String.concat "." p) sp.start.line sp.start.col
  | None -> if defines env.cur then "a definition of this file" else "an (open ..) above this form"

(* the findings of one generated item: [form_at] the (sql-queries ..) form, [premise] the form's (principal ..)
   clause site and its TYPEs (placeholder, TYPE) as Sql_build_premise.forms reads them. A finding is a TYPE premise
   diagnostic, or a re-bound name (namespace, name, what binds it) of the form *)
type finding = Premise of Diag.t | Name of (Loc.span * int list) * (string * string * string * bool)

(* the top-level forms of the file that define [n] in namespace [ns]: their indices *)
let defined_at (tops : Sexp.top list) (ns, n) =
  List.concat
    (List.mapi
       (fun i (t : Sexp.top) ->
         match t.form.node with
         | List (Paren, h :: nm :: _) -> (
             match (Sexp.ident_name h, ns) with
             | Some ("module" | "functor"), "m" | Some ("fn" | "val"), "v" -> if Sexp.ident_name nm = Some n then [ i ] else []
             | Some "type", "t" -> if Sexp.ident_name nm = Some n then [ i ] else []
             | Some "type", "c" -> if List.mem n (defined t.form) then [ i ] else []
             | _ -> [])
         | _ -> [])
       tops)

let check ~(tops : Sexp.top list) ~form_at ~premise (env : Env.t) (t : Ast.top) (item : Sexp.t) =
  let here = match snd form_at with i :: _ -> i | [] -> max_int in
  let opens = opens_before tops here in
  let heads = match premise with Some (_, tys) -> List.filter_map (fun (p, ty) -> Option.map (fun (tp : Ty.path) -> (List.hd tp.modpath, (p, ty))) (Sql_policy.type_path ty)) tys | None -> [] in
  List.map
    (fun (ns, n) ->
      let by = bound_by env opens (ns, n) in
      match (ns, List.assoc_opt n heads, premise) with
      | "m", Some (p, ty), Some (pat, _) ->
          Premise (Sql_build_premise.not_opaque pat p ty (Sql_policy.clip 120 (Printf.sprintf "at this form `%s` is the module %s binds, not the mint" n by)))
      | _ ->
          (* a definition that is already below the form is visible here because an item above the form uses
             it (the fn plan checks it first); moving it cannot help *)
          let below = by = "a definition of this file" && (match defined_at tops (ns, n) with [] -> false | is -> List.for_all (fun i -> i > here) is) in
          let by = if below then "a definition below this form that an item above uses" else by in
          Name (form_at, (ns, n, by, below)))
    (shadowed env t item)

(* one diagnostic per TYPE premise, one sql/build-shadowed per form naming its first re-bound name and the count of
   the others *)
let diags (fs : finding list) =
  let premise = List.sort_uniq compare (List.filter_map (function Premise d -> Some d | Name _ -> None) fs) in
  let names = List.filter_map (function Name (at, x) -> Some (at, x) | Premise _ -> None) fs in
  let forms = List.sort_uniq (fun (a, _) (b, _) -> compare (snd a) (snd b)) (List.map (fun (at, _) -> (at, ())) names) in
  premise
  @ List.map
      (fun (at, ()) ->
        match List.sort_uniq compare (List.filter_map (fun (at', x) -> if snd at' = snd at then Some x else None) names) with
        | [] -> assert false
        | (ns, n, by, below) :: rest ->
            let more = match rest with [] -> "" | _ -> Printf.sprintf " (and %d more: %s)" (List.length rest) (String.concat " " (List.map (fun (_, n, _, _) -> "`" ^ n ^ "`") rest)) in
            let fix = if below then Some (Printf.sprintf "rename the definition of `%s`, or remove it: it is already below the form" n) else None in
            Sql_build.diag ?fix "shadowed" at
              (Sql_policy.clip 147 (Printf.sprintf "the expansion's %s `%s` is re-bound here by %s%s: the built items need the prelude's" (ns_word ns) n by more)))
      forms
