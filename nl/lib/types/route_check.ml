(* The route pass: every application of [Route.make] in a typed file.
   Its pattern must be a string literal (route/non-literal; Route.make passed as a value or applied to fewer than its
   five arguments is one too), well formed (route/bad-pattern, the compiler's copy of Nl_rt.Route_core.parse_pattern),
   each :name a field of the params record P (route/param-mismatch), and each field in its place (route/param-type):
   a path field is one scalar (not a list, not a body-only JSON field), and a Get/Head/Delete route has no body-only
   JSON field. The fields and their kinds are read from the params argument when it is visible (an inline
   [Route.make-params] application or a same-file top-level val bound to one, as the route-params deriver writes it);
   otherwise the names come from P's record declaration (param-mismatch only) and Route.make checks the rest at run
   time (it aborts). Errors only, phase [route]; it reads [Tast] and never rewrites it. *)

open Tast

let make_ml = "Nl_rt.Route.make"
let params_ml = "Nl_rt.Route_core.make"
let field_mls = [ ("Nl_rt.Route_core.field", `Scalar); ("Nl_rt.Route_core.list_field", `List); ("Nl_rt.Route_core.json_field", `Json) ]
let prelude_ml = Sql_check.prelude_ml
let unwrap = Sql_check.unwrap
let clip = Sql_check.clip

exception Found

let mentions (f : file) =
  try
    List.iter (Infer.iter_expr (fun e -> if prelude_ml e = Some make_ml then raise Found)) (Sql_check.roots f);
    false
  with Found -> true

(* ---------- the pattern: a copy of Nl_rt.Route_core.parse_pattern (test_route.ml checks they agree) ---------- *)

type seg = Lit of string | Param of string

let lit_byte c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true | _ -> false

let param_name s =
  s <> ""
  && (match s.[0] with 'a' .. 'z' -> true | _ -> false)
  && String.for_all (fun c -> match c with 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) s

let clip_seg s = if String.length s <= 24 then s else String.sub s 0 21 ^ "..."

let parse_pattern s =
  let n = String.length s in
  if n = 0 then Error "the pattern is empty"
  else if s.[0] <> '/' then Error "a pattern starts with /"
  else if n = 1 then Ok []
  else
    let rec go acc seen parts =
      match parts with
      | [] -> Ok (List.rev acc)
      | "" :: _ -> Error "a pattern has no empty segment (// or a trailing /)"
      | p :: rest ->
          if p.[0] = ':' then
            let name = String.sub p 1 (String.length p - 1) in
            if not (param_name name) then Error ("`" ^ clip_seg p ^ "` is not a parameter: write :name (a-z, 0-9, -)")
            else if List.mem name seen then Error ("`:" ^ clip_seg name ^ "` appears twice")
            else go (Param name :: acc) (name :: seen) rest
          else if p = "." || p = ".." then Error "a pattern segment is never . or .."
          else if String.for_all lit_byte p then go (Lit p :: acc) seen rest
          else Error ("segment `" ^ clip_seg p ^ "` has a byte outside a-z A-Z 0-9 - . _ ~")
    in
    go [] [] (String.split_on_char '/' (String.sub s 1 (n - 1)))

(* ---------- the params argument ---------- *)

let diag code (e : expr) msg = Diag.make ~code ~span:e.loc ~path:e.path msg

(* Local aliases: a scope maps a local name bound by a plain [let] to its right-hand side and the
   scope that right-hand side was checked in; every other binder of the name (a lambda or fn parameter, a pattern, a
   letrec, a parallel branch) hides it. A name bound by the same [let] is hidden in its own right-hand sides, so a
   sequential or a parallel reading resolves nothing wrongly. *)
type scope = Scope of (string * (expr * scope)) list

let empty = Scope []
let hide names (Scope l) = Scope (List.filter (fun (n, _) -> not (List.mem n names)) l)

let rec pat_vars acc = function
  | PWild | PLit _ -> acc
  | PVar x -> x :: acc
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.fold_left pat_vars acc ps
  | PCons (a, b) -> pat_vars (pat_vars acc a) b
  | PRecord (fs, _) -> List.fold_left (fun acc (_, x, _) -> x :: acc) acc fs
  | PAs (p, x) -> pat_vars (x :: acc) p

(* [e] with a local alias followed (a few steps), with the scope its expression is read in; [vals] follows a
   same-file top-level val too *)
let rec resolve vals f depth sc (e : expr) =
  let e = unwrap e in
  if depth = 0 then (e, sc)
  else
    match e.e with
    | Var { def = None; nli = None; ml; _ } -> (
        let (Scope l) = sc in
        match List.assoc_opt ml l with Some (rhs, sc') -> resolve vals f (depth - 1) sc' rhs | None -> (e, sc))
    | Var { def = Some d; nli = None; _ } -> (
        match Sql_check.lookup vals f d with Some b -> resolve vals f (depth - 1) empty b | None -> (e, sc))
    | _ -> (e, sc)

(* the method's kind: a constructor Ui.Get / Head / Delete takes query values, Ui.Post / Put / Patch a JSON body,
   at the call or through a same-file val or a local let; None otherwise (Route.make checks it at run time) *)
let method_of vals f sc (e : expr) =
  match (fst (resolve vals f 4 sc e)).e with
  | Ctor { ml; args = []; _ } -> (
      let last = match List.rev (String.split_on_char '.' ml) with x :: _ -> x | [] -> ml in
      match last with "Get" | "Head" | "Delete" -> Some (`Query, last) | "Post" | "Put" | "Patch" -> Some (`Body, last) | _ -> None)
  | _ -> None

(* the (name, kind) fields of a visible params codec: [Route.make-params [(Route.field "n" "w" c) ...] enc dec] inline,
   or a same-file top-level val or a local let bound to one (followed a few steps) *)
let visible_fields vals (f : file) sc (p : expr) =
  let field (e : expr) =
    match (unwrap e).e with
    | App (h, name :: _) -> (
        match (Option.bind (prelude_ml (unwrap h)) (fun ml -> List.assoc_opt ml field_mls), (unwrap name).e) with
        | Some k, Lit (Ast.LString n) -> Some (n, k)
        | _ -> None)
    | _ -> None
  in
  let rec go depth sc (p : expr) =
    let p = unwrap p in
    match p.e with
    | App (h, fs :: _) when prelude_ml (unwrap h) = Some params_ml -> (
        match (unwrap fs).e with
        | List items ->
            let got = List.filter_map field items in
            if List.length got = List.length items then Some got else None
        | _ -> None)
    | Var { nli = None; _ } when depth > 0 -> (
        match resolve vals f 1 sc p with q, sc' when q != p -> go (depth - 1) sc' q | _ -> None)
    | _ -> None
  in
  go 4 sc p

(* the record P of [(Route.params P)] and its field names, when P is a record of the file or of an import *)
let record_fields records (p : expr) =
  match Ty.repr p.ty with
  | Ty.TCon ({ modpath = [ "Route" ]; name = "params" }, [ t ]) -> (
      match Ty.repr t with
      | Ty.TCon (path, _) when List.mem_assoc path records -> Some (Ty.path_to_string path, List.map fst (List.assoc path records))
      | Ty.TCon ({ modpath = []; name = "unit" }, []) -> Some ("unit", [])
      | _ -> None)
  | _ -> None

let pname (p : expr) = match Ty.repr p.ty with Ty.TCon (_, [ t ]) -> Ty.to_string t | _ -> "the params"

let check_app records vals f sc (h : expr) args acc =
  match args with
  | _ when List.length args < 5 -> diag "route/non-literal" h "apply `Route.make` to its method, pattern, params and reply codecs in one call" :: acc
  | m :: pat :: params :: _ -> (
      match (unwrap pat).e with
      | Lit (Ast.LString s) -> (
          let lit = unwrap pat in
          match parse_pattern s with
          | Error e -> diag "route/bad-pattern" lit (clip 150 e) :: acc
          | Ok segs -> (
              let pnames = List.filter_map (function Param n -> Some n | Lit _ -> None) segs in
              let fields = visible_fields vals f sc params in
              let names =
                match fields with Some fs -> Some (List.map fst fs) | None -> Option.map snd (record_fields records params)
              in
              let tname = clip 40 (pname params) in
              let acc =
                match names with
                | None -> acc
                | Some names ->
                    List.fold_left
                      (fun acc n ->
                        if List.mem n names then acc
                        else
                          diag "route/param-mismatch" lit
                            (Printf.sprintf "`:%s` is not a field of `%s` (its fields: %s)" (clip 30 n) tname
                               (clip 60 (if names = [] then "none" else String.concat ", " names)))
                          :: acc)
                      acc (List.rev pnames)
              in
              match fields with
              | None -> acc
              | Some fs ->
                  List.fold_left
                    (fun acc (n, k) ->
                      let in_path = List.mem n pnames in
                      match (k, in_path, method_of vals f sc m) with
                      | (`List | `Json), true, _ ->
                          diag "route/param-type" lit
                            (Printf.sprintf "field `%s` of `%s` is in the path: a segment is one int, bool, Req.text, Date.t or enum value" (clip 30 n) tname)
                          :: acc
                      | `Json, false, Some (`Query, mname) ->
                          diag "route/param-type" lit
                            (Printf.sprintf "field `%s` of `%s` is a JSON body value: a `%s` route takes path and query values only" (clip 30 n) tname mname)
                          :: acc
                      | _ -> acc)
                    acc (List.rev fs)))
      | _ -> diag "route/non-literal" pat "the route pattern must be a string literal: `Route.make` reads it at compile time" :: acc)
  | _ -> acc

let check_file (f : file) : Diag.t list =
  let records = Sql_check.records f in
  let vals = lazy (Sql_check.top_vals f) in
  let acc = ref [] and heads = ref [] in
  let is_make e = prelude_ml e = Some make_ml in
  let visit sc (e : expr) =
    match e.e with
    | App (h, args) when is_make (unwrap h) ->
        heads := unwrap h :: !heads;
        acc := check_app records (Lazy.force vals) f sc (unwrap h) args !acc
    | Var _ when is_make e && not (List.memq e !heads) ->
        acc := diag "route/non-literal" e "`Route.make` passed as a value: apply it to a literal pattern at the call" :: !acc
    | _ -> ()
  in
  (* Infer.iter_expr's walk (parents before children), carrying the local aliases in scope *)
  let rec walk sc (e : expr) =
    visit sc e;
    let go = walk sc in
    match e.e with
    | Lit _ | Var _ | Todo _ | Unreachable | Omit -> ()
    | Ctor { args; _ } | List args | Tuple args | Do args -> List.iter go args
    | App (x, xs) -> go x; List.iter go xs
    | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
    | Update (x, fs, _) -> go x; List.iter (fun (_, y) -> go y) fs
    | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) -> go x
    | RuntimeCheck (_, p, k) -> go p; go k
    | Assert (x, _) | Assume x -> go x
    | Lambda (ps, b) -> walk (hide (List.map fst ps) sc) b
    | Let (bs, b) ->
        let bound = List.fold_left (fun acc (p, _) -> pat_vars acc p) [] bs in
        let inner = hide bound sc in
        List.iter (fun (_, x) -> walk inner x) bs;
        let (Scope l) = inner in
        let aliases = List.filter_map (function PVar x, rhs -> Some (x, (rhs, inner)) | _ -> None) bs in
        (* a name bound twice by one let is hidden, not aliased *)
        let aliases = List.filter (fun (x, _) -> List.length (List.filter (( = ) x) bound) = 1) aliases in
        walk (Scope (aliases @ l)) b
    | LetQ { binds; body; _ } ->
        let bound = List.fold_left (fun acc (p, _, _) -> pat_vars acc p) [] binds in
        let inner = hide bound sc in
        List.iter (fun (_, x, _) -> walk inner x) binds;
        walk inner body
    | Letrec (fs, b) ->
        let names = List.map (fun (n, _, _, _) -> n) fs in
        let inner = hide names sc in
        List.iter (fun (_, ps, _, x) -> walk (hide (List.map fst ps) inner) x) fs;
        walk inner b
    | If (a, b, c) -> go a; go b; go c
    | Match (s, cls) ->
        go s;
        List.iter
          (fun (c : Tast.clause) ->
            let inner = hide (pat_vars [] c.pat) sc in
            Option.iter (walk inner) c.guard;
            walk inner c.body)
          cls
    | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
    | Parallel { pool; binds; body } ->
        go pool;
        List.iter (fun (_, x) -> go x) binds;
        walk (hide (List.map fst binds) sc) body
    | Unsafe (x, _) -> go x
  in
  List.iter (walk empty) (Sql_check.roots f);
  Diag.sort !acc
