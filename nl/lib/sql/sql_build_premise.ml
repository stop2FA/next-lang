(* The staff and principal TYPE premise of a (sql-queries ..) form, judged by the text checker's own
   predicates (Sql_policy.type_path, Sql_policy.premise) and reported once, at the form's (principal ..)
   clause, with the hand text's code and fix hint. Neither needs z3, so both run under --no-refine. Here
   and not in Sql_build_expand: Sql_policy reads the typed tree (Infer), and Infer depends on Expand,
   which calls the expander (module cycle); the driver calls this before and after typing. *)

let lc = String.lowercase_ascii
let bare p = if String.length p > 0 && p.[0] = '@' then String.sub p 1 (String.length p - 1) else p

(* every top-level (sql-queries ..) form with a (principal ..) clause whose policy resolves: (top index, clause site,
   the TYPEs its built texts send: (placeholder, TYPE)). The staff TYPE only with a login clause (no Staff-as case
   without one); the minted TYPE always *)
let forms ~file (tops : Sexp.top list) =
  List.concat
    (List.mapi
       (fun i (t : Sexp.top) ->
         if not (Sql_build.is_form t.form) then []
         else
           match Sql_build.parse t.form with
           | Error _ -> []
           | Ok f -> (
               match (Sql_build.principal_site f, Sql_build_expand.resolve ~file tops f) with
               | Some (_, at), Ok l ->
                   let pol = Sql_build.loaded_policy l in
                   let login = List.exists (fun (c : Sql_policy_item.clause) -> match c.c with Sql_policy_item.Login _ -> true | _ -> false) pol.clauses in
                   let tys =
                     List.filter_map
                       (fun (c : Sql_policy_item.clause) ->
                         match c.c with
                         | Sql_policy_item.Staff_clause { param; ty; _ } when login -> Some (lc (bare param), ty)
                         | Sql_policy_item.Principal_param { param; ty } -> Some (lc (bare param), ty)
                         | _ -> None)
                       pol.clauses
                   in
                   [ (i, at, tys) ]
               | _ -> []))
       tops)

(* the hand text's diagnostic (Sql_policy.check_file): code, fix hint and wording *)
let not_opaque ((span, path) : Loc.span * int list) p ty why =
  let m = Printf.sprintf "`@%s`: `%s` is not opaque to the program: %s" p ty why in
  Diag.make ~code:"sql/policy-principal-type" ~span ~path
    ~fixes:[ { Diag.title = Printf.sprintf "make %s abstract in a flat module whose producers take only unit or Eio.env" ty; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Sql_policy.clip 160 m)

(* before typing: a TYPE with no module path (a bare type of the file, string) cannot be a mint; the built items
   would name its encoder (string-to-sql) and fail to type. The text checker's Sql_policy.premise refuses it with
   this reason when type_path is None *)
let before ~file tops =
  List.concat_map
    (fun (_, at, tys) ->
      List.filter_map (fun (p, ty) -> if Sql_policy.type_path ty = None then Some (not_opaque at p ty "it is declared outside a module with a signature") else None) tys)
    (forms ~file tops)

(* after typing: the mint rule over TYPE's module (Sql_policy.premise); the forms it refuses, by top index, so the
   second check's copies at the built literals are not reported as internal/ice *)
let after ~file tops (f : Tast.file) =
  List.concat_map
    (fun (i, at, tys) ->
      List.filter_map
        (fun (p, ty) ->
          if Sql_policy.type_path ty = None then None
          else match Sql_policy.premise f ty with Error why -> Some (i, not_opaque at p ty why) | Ok _ -> None)
        tys)
    (forms ~file tops)
