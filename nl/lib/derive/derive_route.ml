(* The route-params deriver. On a record P it builds the params codec [P-route-params : (Route.params P)]:
   per live field its name, wire name ((key "w") or the name) and the codec of
   its type; the encoder writes each field's texts by wire name; the decoder reads them back through a lookup by
   wire name, field by field with let?, and stops at the first bad one. On a variant of nullary constructors it
   builds the field codec [T-route-param : (Route.param T)], the constructors by wire tag ((key "w") or the name).
   A field type is int (the browser's range), bool, Req.text, Date.t, a type T with the hook T-route-param, or a
   (list t) of one of those (a repeated query key); a string or char anywhere is expand/derive-unsupported naming the
   field (request text). Any other field type is a body-only JSON field:
   [Route.json-field], written as one JSON text by its to-req-json encoder ([Req.json-out-text]) and read back by
   [Route.one-json] through its of-req-json decoder; Route.make and the checker refuse it in the path and on GET, HEAD
   and DELETE (route/param-type). *)

open Derive_util

let deriver = "route-params"
let params_kind = "route-params"
let param_kind = "route-param"
let accepted = "int, bool, Req.text, Date.t, a nullary variant or a list of one"
let leaf_params = [ ("int", "Route.int-param"); ("bool", "Route.bool-param"); ("Req.text", "Route.text-param"); ("Date.t", "Route.date-param") ]

let unsup ?(fix = "hand-write the codec") at msg = diag "expand/derive-unsupported" at ~fixes:[ hint fix ] (clip 160 msg)

(* the group member named [n], when it is not a variant of nullary constructors (its T-route-param would not exist) *)
let not_enum (group : tyinfo list) n =
  List.exists (fun ti -> ti.name = n && not (ti.ctors <> [] && List.for_all (fun c -> c.cargs = []) ti.ctors)) group

(* the codec of the scalar field type [ty], or why it is refused *)
let scalar group (ty : Sexp.t) : (Sexp.t, string) result =
  match ty.node with
  | Atom (Ident, n) when List.mem_assoc n leaf_params && prelude_named n -> Ok (atom (List.assoc n leaf_params))
  | Atom (Ident, ("string" | "char")) -> Error "request text: type it `Req.text`"
  | Atom (Ident, n) when String.contains n '.' && prelude_named n -> Error (Printf.sprintf "`%s` has no route-param" (clip 24 n))
  | Atom (Ident, ("float" | "unit" | "exn")) -> Error "not a path or query value"
  | Atom (Ident, n) when not_enum group n -> Error (Printf.sprintf "`%s` is not a nullary variant" (clip 24 n))
  | Atom (Ident, n) -> Ok (atom (fn_name param_kind n))
  | _ -> Error "not a path or query value"

(* (is_list, codec) of field [f] *)
let field_codec group f : (bool * Sexp.t, string) result =
  match f.fty.node with
  | List (Paren, [ h; a ]) when Sexp.ident_name h = Some "list" -> (
      match a.node with
      | Atom _ -> Result.map (fun c -> (true, c)) (scalar group a)
      | _ -> Error "a list field holds scalars")
  | _ -> Result.map (fun c -> (false, c)) (scalar group f.fty)

(* a field's codec: a path/query value ([`Param (is_list, codec)]), a body-only JSON value ([`Json]), or why it is
   refused: only request text (a string or char anywhere in the type) *)
let field_kind group f =
  match field_codec group f with
  | Ok (l, c) -> Ok (`Param (l, c))
  | Error _ -> ( match Derive_serial.plain_text f.fty with Some _ -> Error "request text: type it `Req.text`" | None -> Ok `Json)

(* a handle or provenance type (Sql/Mssql handles, Secret.t, ...) anywhere in a live field's type: refused as by every
   other deriver (Derive_util.provenance_refused); checked before the field kinds, which would read it as a JSON field *)
let provenance_refusals ti =
  List.filter_map
    (fun f ->
      if f.opaque then None
      else
        Option.map
          (fun why ->
            unsup f.fsx ~fix:"mark the field (opaque)"
              (Printf.sprintf "`route-params` field %s : %s: %s" (clip 16 f.fname) (clip 20 (Sexp.to_string f.fty)) why))
          (provenance_reason ~deriver f.fty))
    ti.fields

let check_record group ti =
  match provenance_refusals ti with
  | _ :: _ as ds -> ds
  | [] ->
  List.concat_map
    (fun f ->
      if f.opaque then
        if f.default = None then
          [ diag "expand/derive-attr" f.fsx ~fixes:[ hint "add (default e), the value the decoder supplies" ]
              (Printf.sprintf "opaque field %s needs (default e)" (clip 40 f.fname)) ]
        else []
      else
        match field_kind group f with
        | Ok _ -> []
        | Error why ->
            [ unsup f.fsx ~fix:("type it " ^ accepted ^ " (a nullary variant deriving route-params)")
                (Printf.sprintf "`route-params` field %s : %s: %s (%s)" (clip 16 f.fname) (clip 20 (Sexp.to_string f.fty)) why accepted) ])
    ti.fields
  @
  let ctors = List.map (fun f -> { cname = f.fname; cargs = []; ckey = Some f.key; csx = f.fsx }) (live ti.fields) in
  key_dups ~what:"wire name" ~kind:"fields" ~ctors ~tag_of:(fun c -> Option.value c.ckey ~default:c.cname) ti

let tag_of c = Option.value c.ckey ~default:c.cname

let check_variant ti =
  List.filter_map
    (fun c ->
      if c.cargs = [] then None
      else
        Some
          (unsup c.csx ~fix:"drop the payload"
             (Printf.sprintf "`route-params` on a variant: constructor %s has a payload; a path or query value is a nullary constructor"
                (clip 40 c.cname))))
    ti.ctors
  @ key_dups ~what:"wire tag" ~tag_of ti

let check group ti =
  if ti.params <> [] then
    [ unsup ti.def (Printf.sprintf "`route-params` derives on a type without parameters; %s has some" (clip 40 ti.name)) ]
  else if ti.fields <> [] then check_record group ti
  else if ti.ctors <> [] then check_variant ti
  else [ unsup ti.def (Printf.sprintf "`route-params` derives on a record or a variant of nullary constructors; %s is neither" (clip 40 ti.name)) ]

let params_ty t = form "Route.params" [ t ]
let param_ty t = form "Route.param" [ t ]
let get_ty = arrow [ atom "string" ] (form "list" [ atom "Req.text" ])

let params_def group ~mark ti =
  let v = marked mark "v" and get = marked mark "get" in
  let fs = live ti.fields in
  let kind f = match field_kind group f with Ok k -> k | Error _ -> invalid_arg "Derive_route.params_def: checked" in
  let fields =
    sq
      (List.map
         (fun f ->
           match kind f with
           | `Param (l, c) -> form (if l then "Route.list-field" else "Route.field") [ str f.fname; str f.key; c ]
           | `Json -> form "Route.json-field" [ str f.fname; str f.key ])
         fs)
  in
  let enc =
    form "lambda"
      [ list [ ann v (self_ty ti) ];
        sq
          (List.map
             (fun f ->
               let value = form "." [ v; atom f.fname ] in
               match kind f with
               | `Param (l, c) -> form "tuple" [ str f.key; form (if l then "Route.put-list" else "Route.put") [ c; value ] ]
               | `Json ->
                   let e = Derive_serial.enc_of_ty Derive_serial.ReqOut ~mark ~params:[] f.fty in
                   form "tuple" [ str f.key; sq [ form "Req.json-out-text" [ apply e [ value ] ] ] ])
             fs) ]
  in
  let x f = marked mark ("x-" ^ f.fname) in
  let binds =
    List.map
      (fun f ->
        let got = list [ get; str f.key ] in
        match kind f with
        | `Param (l, c) -> list [ x f; form (if l then "Route.many" else "Route.one") [ c; str f.key; got ] ]
        | `Json -> list [ x f; form "Route.one-json" [ Derive_serial.dec_of_ty Derive_serial.ReqJson ~mark ~params:[] f.fty; str f.key; got ] ])
      fs
  in
  let value f = match (f.opaque, f.default) with true, Some d -> d | _ -> x f in
  let lit = mk (List (Brace, List.concat_map (fun f -> [ atom f.fname; value f ]) ti.fields)) in
  let ok = form "Ok" [ lit ] in
  let dec = form "lambda" [ list [ ann get get_ty ]; (if binds = [] then ok else form "let?" [ list binds; ok ]) ] in
  form "val" [ atom (fn_name params_kind ti.name); atom ":"; params_ty (self_ty ti); form "Route.make-params" [ fields; enc; dec ] ]

let param_def ti =
  let cases = sq (List.map (fun c -> form "tuple" [ str (tag_of c); atom c.cname ]) ti.ctors) in
  form "val" [ atom (fn_name param_kind ti.name); atom ":"; param_ty (self_ty ti); form "Route.enum-param" [ str ti.name; cases ] ]

let generate ~fresh_mark (group : tyinfo list) ti : ((string * int * Sexp.t) list, Diag.t list) result =
  match check group ti with
  | _ :: _ as ds -> Error ds
  | [] ->
      let m = fresh_mark () in
      if ti.fields <> [] then Ok [ (fn_name params_kind ti.name, m, params_def group ~mark:m ti) ]
      else Ok [ (fn_name param_kind ti.name, m, param_def ti) ]

(* a sig item names no shape, so it declares the record's codec; a variant's T-route-param is declared by hand *)
let sig_vals ~name ~params =
  let self = if params = [] then atom name else list (atom name :: List.map atom params) in
  [ form "val" [ atom (fn_name params_kind name); atom ":"; params_ty self ] ]
