(* The SQL derivers: [sql-params] encodes a record as the named parameters of a query (and, for the
   Mssql constructors, its parameters' server types, [T-sql-types]), [sql-row] decodes a result row into a record, [sql-conflict] maps a unique-constraint name to a nullary
   constructor. A field type is one column: int, bool, float, string (and Req.text, params only), an
   (option a) of one of them, or a type A.b with the hooks A.b-to-sql / A.b-of-sql (the Decimal.cents rule,
   [fn_name]). The decoders are nested matches, so a hook's refined payload reaches the record literal. *)

open Derive_util

let params_name = "sql-params"
let row_name = "sql-row"
let conflict_name = "sql-conflict"
let enc_kind = "to-sql"
let dec_kind = "of-sql"

let wire_ty = form "list" [ form "tuple" [ atom "string"; atom "Sql.value" ] ]
let row_ty t = form "result" [ t; atom "Sql.decode-error" ]
let conflict_ty t = form "option" [ t ]

(* ---- the column types ---- *)

let enc_leaves = [ ("int", "Sql.of-int"); ("bool", "Sql.of-bool"); ("float", "Sql.of-float"); ("string", "Sql.of-string"); ("Req.text", "Sql.of-req-text") ]
let dec_leaves = [ ("int", "Sql.to-int?"); ("bool", "Sql.to-bool?"); ("float", "Sql.to-float?"); ("string", "Sql.to-string?") ]
let collection_heads = [ "list"; "array"; "iarray"; "Hashtbl.t" ]
let array_why = "cast an array in SQL or encode it as text"
(* prelude types that carry no wire hooks *)
let hookless_prelude = [ "Html.t"; "Url.t"; "Idem.key"; "Req.json"; "Duration.t"; "Outcome.t" ]
let one_value_why = "a column is one value: int, bool, float, string, option or a hooked type"

(* why [deriver] refuses the column type [ty]; None when it accepts it *)
let rec column_why ~deriver ~in_option (ty : Sexp.t) : string option =
  match ty.node with
  | Atom (Ident, "Req.text") when deriver = row_name && prelude_named "Req.text" ->
      Some "a column is not request text: type it `string`"
  | Atom (Ident, n) when List.mem_assoc n enc_leaves -> None
  | Atom (Ident, ("unit" | "char")) -> Some one_value_why
  | Atom (Ident, n) when List.mem n hookless_prelude && prelude_named n ->
      Some (Printf.sprintf "`%s` has no -to-sql/-of-sql hook: store a plain value" n)
  | Atom (Ident, n) when in_option && deriver = params_name && String.starts_with ~prefix:"Decimal." n && prelude_named n ->
      (* the refine pass does not assume an option payload's refinement, so the hook's precondition fails *)
      Some "nullable scaled money: encode it as (option int) cents yourself"
  | Atom (Ident, n) when String.length n > 4 && String.sub n 0 4 = "Sql." && prelude_named n ->
      Some (Printf.sprintf "`%s` is not a column type" (clip 40 n))
  | Atom (Ident, _) -> None  (* a hook type *)
  | List (Paren, h :: args) -> (
      match (Sexp.ident_name h, args) with
      | Some n, _ when List.mem n collection_heads -> Some array_why
      | Some "option", [ a ] ->
          if in_option || head_name a = Some "option" then Some "NULL cannot nest: an (option (option a)) has no column encoding"
          else column_why ~deriver ~in_option:true a
      | _ -> Some one_value_why)
  | _ -> Some one_value_why

(* the diagnostics of one field under [deriver] (params or row) *)
let field_diags ~deriver f =
  let bad ?(fix = "hand-write the function") msg = diag "expand/derive-unsupported" f.fsx ~fixes:[ hint fix ] msg in
  let at why = clip 160 (Printf.sprintf "`%s` refuses field %s : %s: %s" deriver (clip 20 f.fname) (clip 24 (Sexp.to_string f.fty)) why) in
  if f.mutable_ then [ bad ~fix:"copy it into an immutable record" (at "a mutable field is not a snapshot") ]
  else if f.opaque then
    if deriver = params_name then
      [ bad ~fix:"drop the field from the parameter record" (at "`sql-params` binds every field of the record") ]
    else if f.default = None then
      [ diag "expand/derive-attr" f.fsx ~fixes:[ hint "add (default e), the value the decoder supplies" ]
          (Printf.sprintf "opaque field %s needs (default e)" (clip 40 f.fname)) ]
    else []
  else
    match provenance_reason ~deriver f.fty with
    | Some why -> [ bad (at why) ]
    | None -> (
        if unsupported f.fty then [ bad (at one_value_why) ]
        else match column_why ~deriver ~in_option:false f.fty with Some why -> [ bad (at why) ] | None -> [])

let check_record ~deriver ti =
  let refuse at msg = [ diag "expand/derive-unsupported" at ~fixes:[ hint "hand-write the function" ] msg ] in
  if ti.fields = [] then
    refuse ti.def (Printf.sprintf "`%s` derives on a record; %s is not one" deriver (clip 40 ti.name))
  else if ti.params <> [] then
    refuse ti.def (Printf.sprintf "`%s` derives on a record without type parameters; %s has some" deriver (clip 40 ti.name))
  else
    let fs = List.concat_map (field_diags ~deriver) ti.fields in
    (* two parameter fields with one wire name: [bind] would take the first and never the second *)
    if deriver <> params_name then fs
    else
      let ctors = List.map (fun f -> { cname = f.fname; cargs = []; ckey = Some f.key; csx = f.fsx }) ti.fields in
      fs @ key_dups ~what:"wire name" ~kind:"fields" ~ctors ~tag_of:(fun c -> Option.value c.ckey ~default:c.cname) ti

(* a constructor's constraint name: its (key "..") or its name lowercased, '-' to '_' (Orders-pkey -> orders_pkey) *)
let constraint_of c =
  match c.ckey with
  | Some k -> k
  | None -> String.map (fun ch -> if ch = '-' then '_' else ch) (String.lowercase_ascii c.cname)

let check_conflict ti =
  let refuse at fix msg = diag "expand/derive-unsupported" at ~fixes:[ hint fix ] msg in
  if ti.ctors = [] then
    [ refuse ti.def "declare a variant of nullary constructors"
        (Printf.sprintf "`sql-conflict` derives on a variant of nullary constructors; %s is not one" (clip 40 ti.name)) ]
  else
    let payloads =
      List.filter_map
        (fun c ->
          if c.cargs = [] then None
          else
            Some
              (refuse c.csx "drop the payload"
                 (Printf.sprintf "`sql-conflict`: constructor %s has a payload; a constraint name maps to a nullary constructor" (clip 40 c.cname))))
        ti.ctors
    in
    payloads @ key_dups ~what:"constraint name" ~tag_of:constraint_of ti

(* ---- sql-params ---- *)

let enc_fn n = match List.assoc_opt n enc_leaves with Some f -> atom f | None -> atom (fn_name enc_kind n)

let enc_field (ty : Sexp.t) x =
  match ty.node with
  | Atom (Ident, n) -> form (Sexp.to_string (enc_fn n)) [ x ]
  | List (Paren, [ _; ({ node = Atom (Ident, n); _ }) ]) (* option *) -> form "Sql.of-option" [ enc_fn n; x ]
  | _ -> invalid_arg "Derive_sql.enc_field: checked"

let params_def ~mark ti =
  let v = marked mark "v" in
  let item f = form "tuple" [ str f.key; enc_field f.fty (form "." [ v; atom f.fname ]) ] in
  form "fn" [ atom (fn_name enc_kind ti.name); list [ ann v (self_ty ti) ]; atom ":"; wire_ty; sq (List.map item ti.fields) ]

(* ---- sql-params' T-sql-types: each parameter's declared server type, by wire name in
   T-to-sql's order; read by the Mssql constructors only. A type without a row is (Sql.Unsupported "<type>"):
   not refused here, Sql_check refuses it at an Mssql constructor and Postgres never reads the list. ---- *)

let types_kind = "sql-types"
let types_ty = form "list" [ form "tuple" [ atom "string"; atom "Sql.sqltype" ] ]
let int_lit n = mk (Atom (Int, string_of_int n))
let dec p s = form "Sql.Decimal" [ int_lit p; int_lit s ]
let nvarchar_max = form "Sql.Nvarchar" [ atom "None" ]

let sqltype_rows =
  [ ("int", form "Sql.Int" [ atom "Sql.I8" ]); ("bool", atom "Sql.Bit"); ("float", form "Sql.Float" [ atom "Sql.F8" ]);
    ("string", nvarchar_max); ("Req.text", nvarchar_max); ("Decimal.cents", dec 19 2); ("Decimal.pnl", dec 19 2);
    ("Decimal.bp", dec 19 4); ("Decimal.ticks", dec 19 4); ("Decimal.micros", dec 19 6);
    ("Instant.t", form "Sql.Datetimeoffset" [ int_lit 6 ]); ("Date.t", atom "Sql.Date") ]

(* an (option a) is a's type: NULL is a value of every server type *)
let sqltype_of (ty : Sexp.t) =
  let ty = match ty.node with List (Paren, [ h; a ]) when Sexp.ident_name h = Some "option" -> a | _ -> ty in
  let row = match ty.node with Atom (Ident, n) when (not (String.contains n '.')) || prelude_named n -> List.assoc_opt n sqltype_rows | _ -> None in
  match row with Some t -> t | None -> form "Sql.Unsupported" [ str (Sexp.to_string ty) ]

let types_def ti =
  let item f = form "tuple" [ str f.key; sqltype_of f.fty ] in
  form "val" [ atom (fn_name types_kind ti.name); atom ":"; types_ty; sq (List.map item ti.fields) ]

(* ---- sql-row ---- *)

let err e = form "Error" [ e ]
let arm p e = list [ p; e ]
let some x = form "Some" [ x ]
let ok x = form "Ok" [ x ]

(* decode the non-NULL value [v] of the column [key] as the non-option type [ty] into [x], then [cont] *)
let dec_present ~mark ~key (ty : Sexp.t) v x cont =
  let n = match ty.node with Atom (Ident, n) -> n | _ -> invalid_arg "Derive_sql.dec_present: checked" in
  match List.assoc_opt n dec_leaves with
  | Some "Sql.to-string?" ->
      form "match" [ form "Sql.to-string?" [ v ]; arm (some x) cont; arm (atom "None") (err (form "Sql.Null-column" [ str key ])) ]
  | Some f ->
      let t = marked mark "t" in
      let text = form "match" [ form "Sql.to-string?" [ v ]; arm (some t) t; arm (atom "None") (str "") ] in
      form "match" [ form f [ v ]; arm (some x) cont; arm (atom "None") (err (form "Sql.Bad-column" [ str key; text ])) ]
  | None ->
      let s = marked mark "s" in
      form "match"
        [ form (fn_name dec_kind n) [ v ]; arm (ok x) cont; arm (err s) (err (form "Sql.Bad-column" [ str key; s ])) ]

let null_check v ~null ~present = form "if" [ form "Sql.null?" [ v ]; null; present ]

(* the decoder's row parameter is named apart from the type and its fields, the unmarked names its body
   holds, so nl expand --raw (marks stripped) captures nothing: row, else sql-row, else row-1, row-2, .. *)
let row_param ti =
  let taken = ti.name :: List.map (fun f -> f.fname) ti.fields in
  let rec pick k = let n = if k = 0 then "row" else if k = 1 then "sql-row" else Printf.sprintf "row-%d" (k - 1) in if List.mem n taken then pick (k + 1) else n in
  pick 0

let dec_field ~mark ~row f cont =
  let v = marked mark ("v-" ^ f.fname) and x = marked mark ("x-" ^ f.fname) in
  let key = f.key in
  let present =
    match f.fty.node with
    | List (Paren, [ _; a ]) (* option *) ->
        let y = marked mark ("y-" ^ f.fname) and e = marked mark "e" in
        form "match"
          [ null_check v ~null:(ok (atom "None")) ~present:(dec_present ~mark ~key a v y (ok (some y)));
            arm (ok x) cont; arm (err e) (err e) ]
    | _ -> null_check v ~null:(err (form "Sql.Null-column" [ str key ])) ~present:(dec_present ~mark ~key f.fty v x cont)
  in
  form "match"
    [ form "Sql.column?" [ marked mark row; str key ];
      arm (atom "None") (err (form "Sql.Missing-column" [ str key ]));
      arm (some v) present ]

(* An (option A.b) field of a hook type is "late": the record is built with None there and then updated with
   {acc with f (Some y)}, so (Some y) is built where the hook's payload y still carries its refinement (the refine
   pass assumes nothing of an option payload bound by a pattern, e.g. (option Decimal.cents)). *)
let late f =
  (not f.opaque)
  && match f.fty.node with List (Paren, [ _; { node = Atom (Ident, n); _ } ]) -> not (List.mem_assoc n dec_leaves) | _ -> false

let late_field ~mark ~row f acc (cont : Sexp.t -> Sexp.t) =
  let v = marked mark ("v-" ^ f.fname) and y = marked mark ("y-" ^ f.fname) and s = marked mark "s" and e = marked mark "e" in
  let key = f.key in
  let n = match f.fty.node with List (Paren, [ _; a ]) -> Sexp.to_string a | _ -> invalid_arg "Derive_sql.late_field" in
  let updated = mk (List (Brace, [ acc; atom "with"; atom f.fname; some y ])) in
  let present =
    form "match"
      [ form (fn_name dec_kind n) [ v ]; arm (ok y) (ok updated); arm (err s) (err (form "Sql.Bad-column" [ str key; s ])) ]
  in
  let acc' = marked mark ("acc-" ^ f.fname) in
  form "match"
    [ form "Sql.column?" [ marked mark row; str key ];
      arm (atom "None") (err (form "Sql.Missing-column" [ str key ]));
      arm (some v) (form "match" [ null_check v ~null:(ok acc) ~present; arm (ok acc') (cont acc'); arm (err e) (err e) ]) ]

let row_def ~mark ti =
  let rname = row_param ti in
  let row = marked mark rname in
  let value f =
    match (f.opaque, f.default) with true, Some e -> e | _ when late f -> atom "None" | _ -> marked mark ("x-" ^ f.fname)
  in
  let lit = mk (List (Brace, List.concat_map (fun f -> [ atom f.fname; value f ]) ti.fields)) in
  let lates = List.filter late ti.fields in
  let tail =
    if lates = [] then ok lit
    else
      let acc0 = marked mark "acc" in
      (* each late field continues with the next; the last returns its accumulator *)
      let rec chain acc = function
        | [] -> ok acc
        | f :: rest -> late_field ~mark ~row:rname f acc (fun acc' -> chain acc' rest)
      in
      form "let" [ list [ list [ acc0; lit ] ]; chain acc0 lates ]
  in
  let body = List.fold_right (fun f cont -> if f.opaque || late f then cont else dec_field ~mark ~row:rname f cont) ti.fields tail in
  form "fn" [ atom (fn_name dec_kind ti.name); list [ ann row (atom "Sql.row") ]; atom ":"; row_ty (self_ty ti); body ]

(* ---- sql-conflict ---- *)

let conflict_def ~mark ti =
  let s = marked mark "s" in
  let arms = List.map (fun c -> arm (str (constraint_of c)) (some (atom c.cname))) ti.ctors @ [ arm wild (atom "None") ] in
  form "fn" [ atom (fn_name dec_kind ti.name); list [ ann s (atom "string") ]; atom ":"; conflict_ty (self_ty ti); form "match" (s :: arms) ]

(* ---- the impls ---- *)

let one name ~fresh_mark def check ti =
  match check ti with
  | _ :: _ as ds -> Error ds
  | [] ->
      let m = fresh_mark () in
      Ok [ (name ti, m, def ~mark:m ti) ]

let generate_params ~fresh_mark (_ : tyinfo list) ti =
  match one (fun ti -> fn_name enc_kind ti.name) ~fresh_mark params_def (check_record ~deriver:params_name) ti with
  | Error _ as e -> e
  | Ok defs -> Ok (defs @ [ (fn_name types_kind ti.name, fresh_mark (), types_def ti) ])

let generate_row ~fresh_mark (_ : tyinfo list) ti =
  one (fun ti -> fn_name dec_kind ti.name) ~fresh_mark row_def (check_record ~deriver:row_name) ti

let generate_conflict ~fresh_mark (_ : tyinfo list) ti =
  one (fun ti -> fn_name dec_kind ti.name) ~fresh_mark conflict_def check_conflict ti

let self ~name ~params = if params = [] then atom name else list (atom name :: List.map atom params)
let val_ n t = form "val" [ atom n; atom ":"; t ]
let sig_params ~name ~params = [ val_ (fn_name enc_kind name) (arrow [ self ~name ~params ] wire_ty); val_ (fn_name types_kind name) types_ty ]
let sig_row ~name ~params = [ val_ (fn_name dec_kind name) (arrow [ atom "Sql.row" ] (row_ty (self ~name ~params))) ]
let sig_conflict ~name ~params = [ val_ (fn_name dec_kind name) (arrow [ atom "string" ] (conflict_ty (self ~name ~params))) ]
