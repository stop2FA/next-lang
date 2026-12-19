(* Exhaustiveness, redundancy and row subtraction (04 §1, 03 §6.1, 10 §4-§5).

   Maranget's usefulness algorithm on a matrix of typed patterns: a pattern vector q is useful
   against the matrix P when some value matches q and no row of P. An arm is redundant when its
   pattern is not useful against the unguarded arms before it; a match is exhaustive when the
   wildcard is not useful against all unguarded arms, and the witnesses of that usefulness are
   the missing patterns (02 §3.4 syntax).

   Patterns carry no types, so the type of every column is rediscovered from the scrutinee type
   and the constructor declarations in [Env] ([space]). A column whose type is unknown falls back
   to the constructors that occur in it. Rows are read with the pure [Ty.view_row]; a row that is
   still open when the match is checked is complete for missing patterns (its tags are all that
   is known, and [finalize] closes it to them) but incomplete for redundancy, so a catch-all
   [(Error e)] on it is never reported.

   GADT index refinement: a GADT column's space holds only the constructors [Gadt.possible] at its
   type under the equations in force on the path, and each carries the equations it adds; [useful]
   and [witnesses] continue a specialised GADT head under those. Without GADTs the equations are [] and
   every space holds all the constructors of its type. *)

type head =
  | Ctor of string  (* declared variant constructor, including option and result *)
  | Tag of string  (* error-row tag *)
  | Bool of bool
  | Unit
  | Nil
  | Cons
  | Tuple of int
  | Lit of Ast.lit  (* int, float, string, char *)

type p = Any | Con of head * p list | Or of p list

(* The value space of a column type: its constructors with their argument types and the
   equations in force under each (the incoming ones; for a GADT constructor, extended with the
   equations its index refinement adds). *)
type space =
  | Sig of (head * Ty.t list * Gadt.eqs) list  (* finite and complete *)
  | Open_row of (head * Ty.t list * Gadt.eqs) list  (* the tags known so far *)
  | Infinite  (* literals, functions, abstract and unknown types *)

let rec norm : Tast.pat -> p = function
  | PWild | PVar _ | PRecord (_, _) -> Any (* a record has one constructor and its fields bind only *)
  | PAs (q, _) -> norm q
  | POr ps -> Or (List.map norm ps)
  | PLit (LBool b) -> Con (Bool b, [])
  | PLit LUnit -> Con (Unit, [])
  | PLit l -> Con (Lit l, [])
  | PCtor (c, _, _, _, Some _) -> Con (Ctor c, [ Any ]) (* an inline record: one payload, its fields bind only *)
  | PCtor (c, ps, tag, _, None) -> Con ((if tag then Tag c else Ctor c), List.map norm ps)
  | PList ps -> List.fold_right (fun q acc -> Con (Cons, [ norm q; acc ])) ps (Con (Nil, []))
  | PCons (a, b) -> Con (Cons, [ norm a; norm b ])
  | PTuple ps -> Con (Tuple (List.length ps), List.map norm ps)

(* ---------- spaces ---------- *)

let unknown () = Ty.TVar (ref (Ty.Unbound (-1, 0)))
let payload_tys = function None -> [] | Some t -> ( match Ty.repr t with Ty.TTuple ts -> ts | _ -> [ t ])
let builtin (p : Ty.path) n = p.modpath = [] && p.name = n

let dedup l = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] l

(* Look a name up at its own module path, then unqualified. *)
let find_at (p : string list) f = match f p with Some _ as r -> r | None -> if p = [] then None else f []

let ctor_tys (ci : Env.ctor_info) args =
  if List.length ci.cparams = List.length args then List.map (Ty.subst (List.combine ci.cparams args)) ci.cargs
  else ci.cargs

(* A GADT constructor's argument types on fresh copies of its own variables, for a column whose
   type is unknown (no result to refine against): every constructor is kept, a conservative
   space. *)
let gadt_ctor_tys (ci : Env.ctor_info) =
  match Ty.instantiate 0 { Ty.vars = ci.cparams; rvars = []; body = Ty.TTuple ci.cargs } with
  | Ty.TTuple ts -> ts
  | _ -> ci.cargs

(* The constructors of a variant or GADT [p] with their argument types and equations. A GADT
   constructor at a known column [col] is kept only when [Gadt.possible] under [eqs], with that
   constructor's argument types and equations; without a column every one is kept under [eqs]. A
   variant constructor carries [eqs] unchanged. *)
let variant ?col env eqs (p : Ty.path) args =
  match find_at p.modpath (fun mp -> Env.lookup_type env mp p.name) with
  | Some { tdef = (`Variant tags | `Gadt tags) as def; _ } ->
      let cs =
        List.filter_map
          (fun c ->
            match find_at p.modpath (fun mp -> Env.lookup_ctor env mp c) with
            | Some ci when ci.cty = p.name -> Some (Ctor c, ci)
            | _ -> None)
          tags
      in
      Some
        (List.filter_map
           (fun (h, ci) ->
             match (def, col) with
             | `Variant _, _ when ci.Env.cfields <> None ->
                 (* an inline record constructor: one payload column (its patterns bind fields only),
                    so a witness reads (C _) *)
                 Some (h, [ Ty.TTuple (ctor_tys ci args) ], eqs)
             | `Variant _, _ -> Some (h, ctor_tys ci args, eqs)
             | `Gadt _, None -> Some (h, gadt_ctor_tys ci, eqs)
             | `Gadt _, Some col -> Option.map (fun (ts, eqs') -> (h, ts, eqs')) (Gadt.possible env ~eqs ci col))
           cs)
  | _ -> None

(* A column type with the equations [eqs] applied at its head ([Ty.repr] when there are none). *)
let expand eqs ty = if eqs = [] then Ty.repr ty else Ty.with_equations eqs (fun () -> Ty.expand ty)

(* [hs]: the heads occurring in the column, used when the type is unknown. [eqs]: the equations in
   force on the path to this column. *)
let rec space env eqs (ty : Ty.t) (hs : head list) : space =
  let plain cs = List.map (fun (h, ts) -> (h, ts, eqs)) cs in
  match expand eqs ty with
  | TCon (p, []) when builtin p "bool" -> Sig (plain [ (Bool true, []); (Bool false, []) ])
  | TCon (p, []) when builtin p "unit" -> Sig (plain [ (Unit, []) ])
  | TCon (p, [ el ]) when builtin p "list" -> Sig (plain [ (Nil, []); (Cons, [ el; ty ]) ])
  | TTuple ts -> Sig (plain [ (Tuple (List.length ts), ts) ])
  | TRow r -> (
      let v = Ty.view_row r in
      let names = dedup (List.map fst v.tags) in
      let cs = plain (List.map (fun n -> (Tag n, payload_tys (List.assoc n v.tags))) names) in
      match v.rest with Closed -> Sig cs | RVar _ -> Open_row cs)
  | TCon (p, args) as col -> ( match variant ~col env eqs p args with Some cs -> Sig cs | None -> Infinite)
  | TVar _ -> (
      match hs with
      | Ctor c :: _ -> (
          match Env.lookup_ctor env [] c with
          | Some ci -> (
              match variant env eqs { modpath = []; name = ci.cty } [] with Some cs -> Sig cs | None -> Infinite)
          | None -> Infinite)
      | (Bool _ | Unit | Nil | Cons | Tuple _) :: _ ->
          let u = unknown () in
          space env eqs
            (match hs with
            | Bool _ :: _ -> Ty.bool_
            | Unit :: _ -> Ty.unit_
            | Tuple n :: _ -> TTuple (List.init n (fun _ -> unknown ()))
            | _ -> Ty.list_ u)
            hs
      | _ -> Infinite)
  | TArrow _ -> Infinite

let space_ctors = function Sig cs | Open_row cs -> cs | Infinite -> []

(* An empty space of a GADT column (every constructor impossible under the equations): a `_`
   there is the only way to write a match on an uninhabited index, so it is not redundant.
   Other empty spaces (a closed empty row) keep their meaning. *)
let empty_gadt env eqs ty =
  match expand eqs ty with
  | TCon (p, _) -> (
      match find_at p.modpath (fun mp -> Env.lookup_type env mp p.name) with
      | Some { tdef = `Gadt _; _ } -> true
      | _ -> false)
  | _ -> false

(* Argument types of [h] in a column of type [ty] and the equations under it; [n] unknowns (and
   [eqs] unchanged) when [h] is not in its space. *)
let arg_tys env eqs ty h n =
  match List.find_opt (fun (h', _, _) -> h' = h) (space_ctors (space env eqs ty [ h ])) with
  | Some (_, ts, eqs') -> (ts, eqs')
  | None -> (List.init n (fun _ -> unknown ()), eqs)

(* ---------- matrices ---------- *)

let anys n = List.init n (fun _ -> Any)

(* The argument vectors of a constructor pattern as [n] columns. A tag whose payload is one tuple
   has the tuple's components as its columns, so (P (tuple a b)) is (P a b) and (P x) binds the
   whole payload. Arguments that cannot be reconciled with [n] give no vector: the pattern then
   matches nothing, which is conservative both for coverage and for redundancy. *)
let rec fit n args =
  if List.length args = n then [ args ]
  else
    match args with
    | [ Any ] -> [ anys n ]
    | [ Con (Tuple m, sub) ] when m = n -> [ sub ]
    | [ Or alts ] -> List.concat_map (fun a -> fit n [ a ]) alts
    | _ -> []

let rec heads rows =
  dedup
    (List.concat_map
       (function Con (h, _) :: _ -> [ h ] | Or alts :: rest -> heads (List.map (fun a -> a :: rest) alts) | _ -> [])
       rows)

let rec specialize h n rows =
  List.concat_map
    (function
      | Any :: rest -> [ anys n @ rest ]
      | Con (h', args) :: rest -> if h' = h then List.map (fun a -> a @ rest) (fit n args) else []
      | Or alts :: rest -> specialize h n (List.map (fun a -> a :: rest) alts)
      | [] -> [])
    rows

let rec default rows =
  List.concat_map
    (function Any :: rest -> [ rest ] | Or alts :: rest -> default (List.map (fun a -> a :: rest) alts) | _ -> [])
    rows

(* [eqs]: the equations in force on the path (03 §4.4): specialising a GADT head continues with
   that constructor's equations, any other head with [eqs] unchanged. *)
let rec useful env eqs tys rows q =
  match (q, tys) with
  | [], _ -> rows = []
  | _, [] -> rows = []
  | Or alts :: qs, _ -> List.exists (fun a -> useful env eqs tys rows (a :: qs)) alts
  | Con (h, args) :: qs, t :: ts ->
      let sts, eqs' = arg_tys env eqs t h (List.length args) in
      let n = List.length sts in
      let rows = specialize h n rows in
      (match fit n args with [] -> true | vs -> List.exists (fun a -> useful env eqs' (sts @ ts) rows (a @ qs)) vs)
  | Any :: qs, t :: ts -> (
      let hs = heads rows in
      match space env eqs t hs with
      | Sig [] when empty_gadt env eqs t -> useful env eqs ts (default rows) qs
      | Sig cs when List.for_all (fun (h, _, _) -> List.mem h hs) cs ->
          List.exists
            (fun (h, sts, eqs') ->
              let n = List.length sts in
              useful env eqs' (sts @ ts) (specialize h n rows) (anys n @ qs))
            cs
      | _ -> useful env eqs ts (default rows) qs)

(* Witness vectors of the wildcard's usefulness. [all]: list every witness (the matrix has one
   column); otherwise only the first, with the first missing constructor at each depth. *)
let rec witnesses ~all env eqs tys rows =
  match tys with
  | [] -> if rows = [] then [ [] ] else []
  | t :: ts -> (
      let hs = heads rows in
      let wild () = List.map (fun w -> Any :: w) (witnesses ~all env eqs ts (default rows)) in
      match space env eqs t hs with
      | Sig [] -> [] (* an empty type, e.g. a closed empty row or an uninhabited GADT index: no value is missing *)
      | (Sig cs | Open_row cs) when hs <> [] ->
          let ws =
            List.concat_map
              (fun (h, sts, eqs') ->
                let n = List.length sts in
                let tys' = sts @ ts in
                List.map
                  (fun w -> Con (h, List.filteri (fun i _ -> i < n) w) :: List.filteri (fun i _ -> i >= n) w)
                  (witnesses ~all:(all && List.length tys' <= 1) env eqs' tys' (specialize h n rows)))
              cs
          in
          if all then ws else List.filteri (fun i _ -> i = 0) ws
      | _ -> wild ())

(* ---------- rendering (02 §3.4) ---------- *)

let escape quote s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when c = quote -> Buffer.add_char b '\\'; Buffer.add_char b c
      | c when Char.code c < 0x20 || Char.code c = 0x7f -> Buffer.add_string b (Printf.sprintf "\\x%02X" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let lit_str : Ast.lit -> string = function
  | LInt n -> string_of_int n
  | LFloat f -> f
  | LString s -> "\"" ^ escape '"' s ^ "\""
  | LChar c -> "'" ^ escape '\'' (String.make 1 c) ^ "'"
  | LBool b -> string_of_bool b
  | LUnit -> "()"

let app name args = if args = [] then name else "(" ^ String.concat " " (name :: args) ^ ")"

let rec show = function
  | Any -> "_"
  | Or alts -> app "or" (List.map show alts)
  | Con (h, args) -> (
      let args = List.map show args in
      match h with
      | Ctor c | Tag c -> app c args
      | Bool b -> string_of_bool b
      | Unit -> "()"
      | Nil -> "[]"
      | Cons -> app "::" args
      | Tuple _ -> app "tuple" args
      | Lit l -> lit_str l)

(* A covered arm as written, binders shown as [_]. *)
let rec show_pat : Tast.pat -> string = function
  | PWild | PVar _ -> "_"
  | PLit l -> lit_str l
  | PCtor (c, ps, _, _, Some names) ->
      let bound = List.filter_map (fun (n, p) -> if p = Tast.PWild then None else Some n) (List.combine names ps) in
      app c [ (if bound = [] then "_" else "{" ^ String.concat " " bound ^ "}") ]
  | PCtor (c, ps, _, _, None) -> app c (List.map show_pat ps)
  | PList ps -> "[" ^ String.concat " " (List.map show_pat ps) ^ "]"
  | PCons (a, b) -> app "::" [ show_pat a; show_pat b ]
  | PTuple ps -> app "tuple" (List.map show_pat ps)
  | PRecord (fs, _) -> "{" ^ String.concat " " (List.map (fun (f, _, _) -> f) fs) ^ "}"
  | PAs (q, _) -> show_pat q
  | POr ps -> app "or" (List.map show_pat ps)

(* The name a missing pattern is reported under: the innermost constructor of a chain of
   one-argument constructors, (Error (Invalid _)) -> Invalid; a pattern without a constructor
   name (a tuple, ::, a literal) is its own text, (tuple false _). *)
let rec label = function
  | Con ((Ctor _ | Tag _), [ (Con _ as q) ]) -> label q
  | Con ((Ctor c | Tag c), _) -> c
  | Con _ as w -> show w
  | Any | Or _ -> "rest"

(* A label inside a (todo "...") string: quotes and backslashes escaped. *)
let todo_text l =
  String.concat "" (List.map (function '"' -> "\\\"" | '\\' -> "\\\\" | c -> String.make 1 c) (List.of_seq (String.to_seq l)))

let and_list = function
  | [] -> ""
  | [ x ] -> x
  | l ->
      let r = List.rev l in
      String.concat ", " (List.rev (List.tl r)) ^ " and " ^ List.hd r

let arms_title ls = (if List.length ls = 1 then "add arm for " else "add arms for ") ^ and_list ls

(* ---------- row subtraction (03 §6.1) ---------- *)

let remaining_tags (row : Ty.row) ~handled =
  List.filter (fun n -> not (List.mem n handled)) (dedup (List.map fst (Ty.view_row row).tags))

let rec irrefutable : Tast.pat -> bool = function
  | PWild | PVar _ | PRecord (_, _) -> true
  | PTuple ps -> List.for_all irrefutable ps
  | PAs (q, _) -> irrefutable q
  | POr ps -> List.exists irrefutable ps
  | PLit LUnit -> true
  | PLit _ | PCtor _ | PList _ | PCons _ -> false

(* The tag an unguarded arm handles completely: (Error (C p ...)) with irrefutable p. *)
let handled_tag : Tast.pat -> string option = function
  | PCtor ("Error", [ PCtor (c, ps, true, _, _) ], false, _, _) when List.for_all irrefutable ps -> Some c
  | _ -> None

(* ---------- diagnostics ---------- *)

let is_error_arm = function Con (Ctor "Error", _) -> true | _ -> false
let is_row_witness = function Con (Ctor "Error", [ Con (Tag _, _) ]) -> true | _ -> false

let scrutinee_row t =
  match Ty.repr t with
  | TCon (p, [ _; e ]) when builtin p "result" -> ( match Ty.repr e with TRow r -> Some r | _ -> None)
  | _ -> None

let check ?(arms = []) ?(decl_site = fun _ -> None) ?(impossible = []) ?(eqs = []) env ~scrutinee (pats : (Tast.pat * bool) list)
    ~(loc : Loc.span) ~path ~last_arm_path : Diag.t list =
  let file = loc.file in
  let site i = match List.nth_opt arms i with Some s -> s | None -> (loc, path @ [ i + 2 ]) in
  (* impossible GADT arms (0-based; reported by Infer) are in neither the matrix nor the
     redundancy scan; the other arms keep their numbers *)
  let numbered = List.filteri (fun i _ -> not (List.mem i impossible)) (List.mapi (fun i x -> (i, x)) pats) in
  let pats = List.map snd numbered in
  (* redundancy: each arm against the unguarded arms before it *)
  let rows, redundant =
    List.fold_left
      (fun (rows, red) (i, (tp, guarded)) ->
        let q = norm tp in
        let red = if useful env eqs [ scrutinee ] rows [ q ] then red else i :: red in
        ((if guarded then rows else rows @ [ [ q ] ]), red))
      ([], []) numbered
  in
  let redundant_diag i =
    let span, apath = site i in
    Diag.make ~code:"total/redundant-arm" ~span ~path:apath
      ~fixes:[ { title = "delete the arm"; applicability = Machine; kind = None; cls = Local; edits = [ Delete { file; path = apath } ] } ]
      (Printf.sprintf "arm %d is unreachable" (i + 1))
  in
  let missing =
    match (List.map List.hd (witnesses ~all:true env eqs [ scrutinee ] rows), space env eqs scrutinee []) with
    | [ Any ], Sig (_ :: _ as cs) -> List.map (fun (h, sts, _) -> Con (h, anys (List.length sts))) cs
        (* no unguarded constructor arm: name every constructor of a finite type rather than _ *)
    | ws, _ -> ws
  in
  let nonexhaustive =
    if missing = [] then []
    else
      let insert text = [ Diag.Insert_after { file; path = last_arm_path; insert_after = text } ] in
      let arms_fix =
        if List.mem Any missing then []
        else
          let complete = witnesses ~all:false env eqs [ scrutinee ] (rows @ List.map (fun w -> [ w ]) missing) = [] in
          [ { Diag.title = arms_title (List.map label missing);
              applicability = (if complete then Machine else Maybe); kind = None; cls = Local;
              edits =
                insert
                  (String.concat " "
                     (List.map (fun w -> Printf.sprintf "(%s (todo \"%s\"))" (show w) (todo_text (label w))) missing)) } ]
      in
      let joined ps = match ps with [] -> None | _ -> Some (String.concat " | " ps) in
      let covered = List.filter_map (fun (tp, g) -> if g then None else Some tp) pats in
      let tys = Ty.to_string scrutinee in
      match scrutinee_row scrutinee with
      | Some r when List.for_all is_row_witness missing ->
          let tag_pats = List.map (function Con (_, [ t ]) -> show t | w -> show w) missing in
          let all_tags =
            List.map (fun (h, sts, _) -> show (Con (Ctor "Error", [ Con (h, anys (List.length sts)) ]))) (space_ctors (space env eqs (Ty.TRow r) []))
          in
          [ Diag.make ~code:"error/row-nonexhaustive" ~span:loc ~path ~expected:(String.concat " | " all_tags)
              ?actual:(joined (List.map show_pat (List.filter (fun tp -> is_error_arm (norm tp)) covered)))
              ~missing:(List.map show missing) ~see:[ "total/nonexhaustive"; "error/row-open-in-sig" ]
              ~fixes:
                (arms_fix
                @ [ { title = "forward the remaining row"; applicability = Maybe; kind = None; cls = Local; edits = insert "((Error e) (Error e))" } ])
              (Printf.sprintf "match on %s leaves %s unhandled" tys (String.concat ", " tag_pats)) ]
      | _ ->
          let secondary =
            match Ty.repr scrutinee with
            | TCon (p, _) -> (
                match decl_site p with Some (s, sp) -> [ (s, sp, Printf.sprintf "type %s declared here" p.name) ] | None -> [])
            | _ -> []
          in
          let n = List.length missing in
          [ Diag.make ~code:"total/nonexhaustive" ~span:loc ~path ~secondary ~expected:tys
              ?actual:(joined (List.map show_pat covered)) ~missing:(List.map show missing) ~see:[ "total/redundant-arm" ]
              ~fixes:
                (arms_fix
                @ [ { title = "add wildcard"; applicability = Maybe; kind = None; cls = Local; edits = insert "(_ (todo \"rest\"))" } ])
              (Printf.sprintf "match on %s misses %d case%s" tys n (if n = 1 then "" else "s")) ]
  in
  nonexhaustive @ List.map redundant_diag (List.rev redundant)
