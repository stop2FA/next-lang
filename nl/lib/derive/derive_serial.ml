(* The yojson and sexp derivers (08 §3.2, §3.3): T-to-F and T-of-F for the wire format F.
   Both formats share one structural walk (records, variants, tuples, lists, options, results,
   aliases and type parameters); [fmt] only chooses how a wire value is built and taken apart.
   Encoders are total; decoders return (result T (| (Json_error string))) (resp. Sexp_error)
   and chain with let?, so the derived code never trips error/string-row (03 §6.1). *)

open Derive_util

(* [ReqJson]: the decoder-only wire of `of-req-json`, a [Req.json] viewed
   through [Req.view-json] whose string leaf is [Req.text]; it shares the JSON shapes of [Json]. *)
(* [ReqOut]: the encoder-only wire of `to-req-json`, the inverse of [ReqJson]: JSON text built
   with the Req.json-* writer items, typed [Req.json-out]: an opaque fragment only the writers mint, so no caller
   splices raw text into a document; its one exit [Req.json-out-text] gives [Req.text] (a written leaf is still
   request bytes). *)
type fmt = Json | Sx | ReqJson | ReqOut

let fmt_name = function Json -> "yojson" | Sx -> "sexp" | ReqJson | ReqOut -> "req-json"
let deriver_name = function Json -> "yojson" | Sx -> "sexp" | ReqJson -> "of-req-json" | ReqOut -> "to-req-json"
let is_req f = f = ReqJson || f = ReqOut
let enc_kind f = "to-" ^ fmt_name f
let dec_kind f = "of-" ^ fmt_name f
let wire f = atom (match f with Json -> "Yojson.Safe.t" | Sx -> "Sexp.t" | ReqJson -> "Req.json" | ReqOut -> "Req.json-out")
let err_tag = function Json | ReqJson | ReqOut -> "Json_error" | Sx -> "Sexp_error"
let row f = form "|" [ form (err_tag f) [ atom "string" ] ]
let result_ty f t = form "result" [ t; row f ]
let self ~name ~params = if params = [] then atom name else list (atom name :: List.map atom params)

(* ---- wire values ---- *)

let jc c args = form ("Yojson.Safe." ^ c) args
let jmake c = form "Yojson.Safe.make" [ c ]
let jnull = atom "Yojson.Safe.Null"

(* a constructor of the JSON view of [f]: Yojson.Safe.view or Req.json-view *)
let jv f c args = form ((match f with ReqJson | ReqOut -> "Req." | _ -> "Yojson.Safe.") ^ c) args
let jvnull f = atom (match f with ReqJson | ReqOut -> "Req.Null" | _ -> "Yojson.Safe.Null")
let no_encoder () = invalid_arg "Derive_serial: of-req-json has no encoder"

(* the wire value of the nl string expression [s] *)
let w_text f s =
  match f with Json -> jmake (jc "String" [ s ]) | Sx -> form "Sexp.Atom" [ s ] | ReqOut -> form "Req.json-string" [ s ] | ReqJson -> no_encoder ()

(* the wire value of the nl list expression [items] of wire values *)
let w_seq f items =
  match f with Json -> jmake (jc "List" [ items ]) | Sx -> form "Sexp.List" [ items ] | ReqOut -> form "Req.json-array" [ items ] | ReqJson -> no_encoder ()

(* a tagged wire value: json ["C", a..], sexp (C a..), a nullary sexp constructor is the atom C *)
let w_ctor f name args =
  match (f, args) with
  | Sx, [] -> form "Sexp.Atom" [ str name ]
  | _ -> w_seq f (sq (w_text f (str name) :: args))

(* a constructor's wire tag is its (key "wire"), else its name; a constructor named
   Unknown with exactly one string payload (Req.text under of-req-json) is the catch-all arm; a variant with
   any key or such an arm is a "wire enum": its nullary constructors are bare strings (a status field of a JSON API) *)
let tag_of c = Option.value c.ckey ~default:c.cname

let is_unknown f c =
  c.cname = "Unknown" && match c.cargs with [ a ] -> Sexp.ident_name a = Some (if is_req f then "Req.text" else "string") | _ -> false

let wire_enum f cs = List.exists (fun c -> c.ckey <> None || is_unknown f c) cs

(* ---- encoding ---- *)

let enc_leaf f head x =
  let text e = w_text f e in
  match (f, head) with
  | Json, "int" -> jmake (jc "Int" [ x ])
  | Json, "float" -> jmake (jc "Float" [ x ])
  | Json, "bool" -> jmake (jc "Bool" [ x ])
  | Json, "unit" -> jmake jnull
  | Sx, "int" -> text (form "Int.to_string" [ x ])
  | Sx, "float" -> text (form "Float.to_string" [ x ])
  | Sx, "bool" -> text (form "Bool.to-string" [ x ])
  | Sx, "unit" -> form "Sexp.List" [ sq [] ]
  | ReqOut, "int" -> form "Req.json-int" [ x ]
  | ReqOut, "float" -> form "Req.json-float" [ x ]
  | ReqOut, "bool" -> form "Req.json-bool" [ x ]
  | ReqOut, "unit" -> atom "Req.json-null"
  (* a Req.text leaf is quoted and escaped; a Req.json field is written back as strict JSON *)
  | ReqOut, "Req.text" -> form "Req.json-text" [ x ]
  | ReqOut, "Req.json" -> form "Req.json-of-tree" [ x ]
  | _, "char" -> text (form "Char.to_string" [ x ])
  | _ (* string *) -> text x

let leaf_heads_of = function
  | ReqJson | ReqOut -> [ "int"; "float"; "bool"; "unit"; "Req.text"; "Req.json" ]  (* string and char are refused (check) *)
  | Json | Sx -> [ "int"; "float"; "string"; "bool"; "char"; "unit" ]

(* A builtin leaf type is encoded or decoded inline rather than through a lambda. *)
let leaf_of f ~ps (ty : Sexp.t) =
  match ty.node with
  | Atom (Ident, h) when List.mem h (leaf_heads_of f) && not (List.mem h ps) -> Some h
  | List (Paren, []) -> Some "unit"
  | _ -> None

(* [enc_app f ~ps enc t v]: the encoding of the value expression [v] of type [t] *)
let enc_app f ~ps enc t v = match leaf_of f ~ps t with Some h -> enc_leaf f h v | None -> apply (enc t) [ v ]

let enc_of_ty f ~mark ~params ty =
  let params = List.map (fun a -> (a, marked mark (fn_name (enc_kind f) a))) params in
  let ps = List.map fst params in
  let x = marked mark "x" and y = marked mark "y" in
  let lam t body = form "lambda" [ list [ ann x t ]; body ] in
  let special recur head args =
    match (head, args) with
    | h, [] when List.mem h (leaf_heads_of f) -> Some (lam (atom h) (enc_leaf f h x))
    | "list", [ t ] -> Some (lam (form "list" [ t ]) (w_seq f (form "List.map" [ recur t; x ])))
    | "array", [ t ] ->
        Some (lam (form "array" [ t ]) (w_seq f (form "List.map" [ recur t; form "Array.to_list" [ x ] ])))
    | "option", [ t ] ->
        let none, some =
          match f with
          | Json -> (jmake jnull, enc_app f ~ps recur t y)
          | Sx -> (form "Sexp.List" [ sq [] ], form "Sexp.List" [ sq [ enc_app f ~ps recur t y ] ])
          | ReqOut -> (atom "Req.json-null", enc_app f ~ps recur t y)
          | ReqJson -> no_encoder ()
        in
        Some (lam (form "option" [ t ]) (form "match" [ x; list [ atom "None"; none ]; list [ list [ atom "Some"; y ]; some ] ]))
    | "result", [ t; e ] ->
        Some
          (lam (form "result" [ t; e ])
             (form "match"
                [ x; list [ list [ atom "Ok"; y ]; w_ctor f "Ok" [ enc_app f ~ps recur t y ] ];
                  list [ list [ atom "Error"; y ]; w_ctor f "Error" [ enc_app f ~ps recur e y ] ] ]))
    | "tuple", (_ :: _ as ts) ->
        let ys = mkvars mark "y" (List.length ts) in
        Some
          (lam (form "tuple" ts)
             (form "let"
                [ list [ list [ form "tuple" ys; x ] ];
                  w_seq f (sq (List.map2 (fun t y -> enc_app f ~ps recur t y) ts ys)) ]))
    | _ -> None
  in
  walk_ty ~kind:(enc_kind f) ~params ~special ty

let param_args ~kind ~ty ~mark ti = List.map (fun a -> ann (marked mark (fn_name kind a)) (ty (atom a))) ti.params
let enc_ty f t = arrow [ t ] (wire f)
let dec_ty f t = arrow [ wire f ] (result_ty f t)

let to_def f ~mark ti =
  let v = marked mark "v" in
  let enc = enc_of_ty f ~mark ~params:ti.params in
  let body =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ ->
        let item fl =
          let e = enc_app f ~ps:ti.params enc fl.fty (form "." [ v; atom fl.fname ]) in
          match f with
          | Json | ReqOut -> form "tuple" [ str fl.key; e ]
          | Sx -> form "Sexp.List" [ sq [ form "Sexp.Atom" [ str fl.key ]; e ] ]
          | ReqJson -> no_encoder ()
        in
        let items = sq (List.map item (live fs)) in
        (match f with
        | Json -> jmake (jc "Assoc" [ items ])
        | Sx -> form "Sexp.List" [ items ]
        | ReqOut -> form "Req.json-object" [ items ]
        | ReqJson -> no_encoder ())
    | [], (_ :: _ as cs), _ ->
        form "match"
          (v
          :: List.map
               (fun c ->
                 let xs = mkvars mark "x" (List.length c.cargs) in
                 if is_unknown f c then
                   list [ ctor_pat c xs; (if f = ReqOut then form "Req.json-text" [ List.hd xs ] else w_text f (List.hd xs)) ]
                 else if c.cargs = [] && wire_enum f cs then list [ ctor_pat c xs; w_text f (str (tag_of c)) ]
                 else list [ ctor_pat c xs; w_ctor f (tag_of c) (List.map2 (fun t x -> enc_app f ~ps:ti.params enc t x) c.cargs xs) ])
               cs)
    | _, _, Some t -> enc_app f ~ps:ti.params enc t v
    | _ -> w_seq f (sq [])
  in
  form "fn"
    [ atom (fn_name (enc_kind f) ti.name);
      list (param_args ~kind:(enc_kind f) ~ty:(enc_ty f) ~mark ti @ [ ann v (self_ty ti) ]);
      atom ":"; wire f; body ]

(* ---- decoding ---- *)

let ok e = form "Ok" [ e ]
let fail f msg = form "Error" [ form (err_tag f) [ msg ] ]
let fails f s = fail f (str s)
let view f j = match f with Json -> form "Yojson.Safe.view" [ j ] | ReqJson | ReqOut -> form "Req.view-json" [ j ] | Sx -> j
let arm p e = list [ p; e ]
let wmatch f j arms = form "match" (view f j :: arms)
let cons h t = form "::" [ h; t ]
let let_ bs body = if bs = [] then body else form "let?" [ list (List.map (fun (x, e) -> list [ x; e ]) bs); body ]

(* the pattern of a wire sequence *)
let seq_pat f items = match f with Json | ReqJson | ReqOut -> jv f "List" [ items ] | Sx -> form "Sexp.List" [ items ]

let seq_match f j items ~bad body = wmatch f j [ arm (seq_pat f items) body; arm wild (fails f bad) ]

let dec_leaf f ~mark j head =
  let n = marked mark "n" and s = marked mark "s" and c = marked mark "c" in
  let bad = fails f ("expected " ^ if head = "Req.text" then "string" else head) in
  let some_ok x = [ arm (list [ atom "Some"; x ]) (ok x); arm (atom "None") bad ] in
  let single_char =
    form "if"
      [ form "=" [ form "String.length" [ s ]; int_lit 1 ];
        form "match" (form "String.get?" [ s; int_lit 0 ] :: some_ok c); bad ]
  in
  let arms =
    match (f, head) with
    | Json, "int" -> [ arm (jc "Int" [ n ]) (ok n) ]
    | Json, "float" -> [ arm (jc "Float" [ n ]) (ok n); arm (jc "Int" [ n ]) (ok (form "Int.to_float" [ n ])) ]
    | Json, "string" -> [ arm (jc "String" [ s ]) (ok s) ]
    | Json, "bool" -> [ arm (jc "Bool" [ n ]) (ok n) ]
    | Json, "unit" -> [ arm jnull (ok (list [])) ]
    | Json, "char" -> [ arm (jc "String" [ s ]) single_char ]
    | Sx, "int" -> [ arm (form "Sexp.Atom" [ s ]) (form "match" (form "Int.of_string?" [ s ] :: some_ok n)) ]
    | Sx, "float" -> [ arm (form "Sexp.Atom" [ s ]) (form "match" (form "Float.of_string?" [ s ] :: some_ok n)) ]
    | Sx, "string" -> [ arm (form "Sexp.Atom" [ s ]) (ok s) ]
    | Sx, "bool" ->
        [ arm (form "Sexp.Atom" [ s ])
            (form "match" [ s; arm (str "true") (ok (bool_lit true)); arm (str "false") (ok (bool_lit false)); arm wild bad ]) ]
    | Sx, "unit" -> [ arm (form "Sexp.List" [ sq [] ]) (ok (list [])) ]
    | Sx, _ (* char *) -> [ arm (form "Sexp.Atom" [ s ]) single_char ]
    | ReqJson, "int" -> [ arm (jv f "Int" [ n ]) (ok n) ]
    | ReqJson, "float" -> [ arm (jv f "Float" [ n ]) (ok n); arm (jv f "Int" [ n ]) (ok (form "Int.to_float" [ n ])) ]
    | ReqJson, "bool" -> [ arm (jv f "Bool" [ n ]) (ok n) ]
    | ReqJson, "unit" -> [ arm (jvnull f) (ok (list [])) ]
    (* the string leaf is request text: Req.String carries a Req.text *)
    | ReqJson, "Req.text" -> [ arm (jv f "String" [ s ]) (ok s) ]
    | (Json | ReqJson | ReqOut), _ -> []
  in
  (* a Req.json field is the identity leaf: the subtree passes through unchanged *)
  if f = ReqJson && head = "Req.json" then ok j else wmatch f j (arms @ [ arm wild bad ])

(* [dec_app f ~mark ~ps dec t a]: the decoding of the wire expression [a] as a [t] *)
let dec_app f ~mark ~ps dec t a = match leaf_of f ~ps t with Some h -> dec_leaf f ~mark a h | None -> apply (dec t) [ a ]

(* decode the list [items] of wire values with [d]: a local recursion *)
let list_of ~mark app items =
  let go = marked mark "go" and xs = marked mark "xs" and h = marked mark "h" and tl = marked mark "tl" in
  let h2 = marked mark "h2" and t2 = marked mark "t2" in
  form "letrec"
    [ list
        [ list
            [ go; list [ xs ];
              form "match"
                [ xs; arm (sq []) (ok (sq []));
                  arm (cons h tl) (let_ [ (h2, app h); (t2, list [ go; tl ]) ] (ok (cons h2 t2))) ] ] ];
      list [ go; items ] ]

(* a tag of the ReqJson wire is request text, so it is matched through the gate Req.one-of? against the
   type's own constructor names (a [Req.text] cannot be matched on a string literal) *)
let gated_str s (named : (string * Sexp.t) list) ~unknown =
  form "match"
    (form "Req.one-of?" [ s; sq (List.map (fun (n, _) -> str n) named) ]
    :: List.map (fun (n, body) -> arm (list [ atom "Some"; str n ]) body) named
    @ [ arm wild unknown ])

let gated_tag f ~mark tag (named : (string * Sexp.t) list) ~unknown ~bad =
  let s = marked mark "s" in
  form "match" [ view f tag; arm (jv f "String" [ s ]) (gated_str s named ~unknown); arm wild bad ]

(* the record literal {k v ..} *)
let record_lit kvs = mk (List (Brace, List.concat_map (fun (k, v) -> [ atom k; v ]) kvs))

let dec_of_ty f ~mark ~params ty =
  let params = List.map (fun a -> (a, marked mark (fn_name (dec_kind f) a))) params in
  let ps = List.map fst params in
  let j = marked mark "j" and items = marked mark "items" and y = marked mark "y" and l = marked mark "l" in
  let lam body = form "lambda" [ list [ ann j (wire f) ]; body ] in
  let special recur head args =
    match (head, args) with
    | h, [] when List.mem h (leaf_heads_of f) -> Some (lam (dec_leaf f ~mark j h))
    | "list", [ t ] -> Some (lam (seq_match f j items ~bad:"expected list" (list_of ~mark (dec_app f ~mark ~ps recur t) items)))
    | "array", [ t ] ->
        Some
          (lam
             (seq_match f j items ~bad:"expected list"
                (let_ [ (l, list_of ~mark (dec_app f ~mark ~ps recur t) items) ] (ok (form "Array.of_list" [ l ])))))
    | "option", [ t ] ->
        Some
          (lam
             (match f with
             | Json | ReqJson | ReqOut -> wmatch f j [ arm (jvnull f) (ok (atom "None")); arm wild (let_ [ (y, dec_app f ~mark ~ps recur t j) ] (ok (form "Some" [ y ]))) ]
             | Sx ->
                 let a = marked mark "a" in
                 wmatch f j
                   [ arm (form "Sexp.List" [ sq [] ]) (ok (atom "None"));
                     arm (form "Sexp.List" [ sq [ a ] ]) (let_ [ (y, dec_app f ~mark ~ps recur t a) ] (ok (form "Some" [ y ])));
                     arm wild (fails f "expected option") ]))
    | "result", [ t; e ] ->
        let a = marked mark "a" and tag = marked mark "tag" in
        let branch name t = let_ [ (y, dec_app f ~mark ~ps recur t a) ] (ok (form name [ y ])) in
        let bad = fails f "expected result" in
        Some
          (lam
             (match f with
             | Json ->
                 wmatch f j
                   [ arm (jc "List" [ sq [ tag; a ] ])
                       (form "match"
                          [ view f tag; arm (jc "String" [ str "Ok" ]) (branch "Ok" t);
                            arm (jc "String" [ str "Error" ]) (branch "Error" e); arm wild bad ]);
                     arm wild bad ]
             | Sx ->
                 let tagged name = form "Sexp.List" [ sq [ form "Sexp.Atom" [ str name ]; a ] ] in
                 wmatch f j
                   [ arm (tagged "Ok") (branch "Ok" t); arm (tagged "Error") (branch "Error" e); arm wild bad ]
             | ReqJson | ReqOut ->
                 wmatch f j
                   [ arm (jv f "List" [ sq [ tag; a ] ])
                       (gated_tag f ~mark tag [ ("Ok", branch "Ok" t); ("Error", branch "Error" e) ] ~unknown:bad ~bad);
                     arm wild bad ]))
    | "tuple", (_ :: _ as ts) ->
        let n = List.length ts in
        let as_ = mkvars mark "a" n and ys = mkvars mark "y" n in
        Some
          (lam
             (seq_match f j items ~bad:"expected tuple"
                (form "match"
                   [ items;
                     arm (sq as_)
                       (let_ (List.map2 (fun (t, a) y -> (y, dec_app f ~mark ~ps recur t a)) (List.combine ts as_) ys)
                          (ok (form "tuple" ys)));
                     arm wild (fails f "expected tuple") ])))
    | _ -> None
  in
  walk_ty ~kind:(dec_kind f) ~params ~special ty

let ctor_expr c xs = if xs = [] then atom c.cname else list (atom c.cname :: xs)

(* the arm body of one constructor given the nl list expression [args] of its wire arguments *)
let ctor_body f ~mark ~dec ti c args =
  let n = List.length c.cargs in
  let as_ = mkvars mark "a" n and xs = mkvars mark "x" n in
  form "match"
    [ args;
      arm (sq as_)
        (let_ (List.map2 (fun (t, a) x -> (x, dec_app f ~mark ~ps:ti.params dec t a)) (List.combine c.cargs as_) xs) (ok (ctor_expr c xs)));
      arm wild (fails f (ti.name ^ ": wrong number of arguments for " ^ c.cname)) ]


let variant_dec f ~mark ~dec ti j all =
  let items = marked mark "items" and tag = marked mark "tag" and args = marked mark "args" and s = marked mark "s" in
  let expected = fails f (ti.name ^ ": expected constructor") in
  (* the Unknown arm takes every unrecognised tag; it is not itself a wire tag *)
  let unk = List.find_opt (is_unknown f) all in
  let cs = List.filter (fun c -> not (is_unknown f c)) all in
  let enum = wire_enum f all in
  let unknown =
    match unk with
    | Some u -> ok (form u.cname [ s ])
    | None -> fail f (form "^" [ str (ti.name ^ ": unknown constructor "); s ])
  in
  let wrong c = fails f (ti.name ^ ": wrong number of arguments for " ^ c.cname) in
  (* a bare string tag: a nullary constructor, or an error for one that takes arguments *)
  let bare_named = List.map (fun c -> (tag_of c, if c.cargs = [] then ok (atom c.cname) else wrong c)) cs in
  match f with
  | Json ->
      let arms =
        List.map (fun c -> arm (jc "String" [ str (tag_of c) ]) (ctor_body f ~mark ~dec ti c args)) cs
        @ [ arm (jc "String" [ s ]) unknown; arm wild expected ]
      in
      let bare =
        if not enum then []
        else
          [ arm (jc "String" [ s ])
              (form "match" (s :: List.map (fun (t, body) -> arm (str t) body) bare_named @ [ arm wild unknown ])) ]
      in
      wmatch f j
        ([ arm (jc "List" [ items ])
            (form "match" [ items; arm (sq []) expected; arm (cons tag args) (form "match" (view f tag :: arms)) ]) ]
        @ bare @ [ arm wild expected ])
  | ReqJson | ReqOut ->
      (* the unknown-constructor error does not echo the request text of the tag *)
      let unknown = match unk with Some _ -> unknown | None -> fails f (ti.name ^ ": unknown constructor") in
      let bare =
        if not enum then []
        else
          [ arm (jv f "String" [ s ])
              (gated_str s bare_named ~unknown) ]
      in
      wmatch f j
        ([ arm (jv f "List" [ items ])
            (form "match"
               [ items; arm (sq []) expected;
                 arm (cons tag args)
                   (gated_tag f ~mark tag (List.map (fun c -> (tag_of c, ctor_body f ~mark ~dec ti c args)) cs) ~unknown ~bad:expected) ]) ]
        @ bare @ [ arm wild expected ])
  | Sx ->
      let by_name last pick = form "match" (tag :: List.map (fun c -> arm (str (tag_of c)) (pick c)) cs @ [ arm wild last ]) in
      let unknown_tag =
        match unk with
        | Some u -> ok (form u.cname [ tag ])
        | None -> fail f (form "^" [ str (ti.name ^ ": unknown constructor "); tag ])
      in
      wmatch f j
        [ arm (form "Sexp.Atom" [ tag ]) (by_name unknown_tag (fun c -> if c.cargs = [] then ok (atom c.cname) else wrong c));
          arm (form "Sexp.List" [ cons (form "Sexp.Atom" [ tag ]) args ])
            (by_name unknown_tag (fun c -> ctor_body f ~mark ~dec ti c args));
          arm wild expected ]

let of_def f ~mark ti =
  let j = marked mark "j" in
  let dec = dec_of_ty f ~mark ~params:ti.params in
  let body =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ ->
        let kvs = marked mark "kvs" in
        (* both lookups are destructors of kvs (04 §2), so the field's value is a sub-term of j *)
        let lookup k = form (match f with Json -> "Yojson.Safe.member?" | ReqJson | ReqOut -> "Req.member?" | Sx -> "Sexp.field?") [ str k; kvs ] in
        let bind fl = marked mark ("f-" ^ fl.fname) in
        let field fl =
          match (fl.opaque, fl.default) with
          | true, Some e -> ok e
          | true, None -> assert false
          | false, _ ->
              let jx = marked mark ("j-" ^ fl.fname) in
              let missing =
                match fl.default with Some e -> ok e | None -> fails f (ti.name ^ ": missing field " ^ fl.key)
              in
              form "match"
                [ lookup fl.key; arm (list [ atom "Some"; jx ]) (dec_app f ~mark ~ps:ti.params dec fl.fty jx); arm (atom "None") missing ]
        in
        let build = let_ (List.map (fun fl -> (bind fl, field fl)) fs) (ok (record_lit (List.map (fun fl -> (fl.fname, bind fl)) fs))) in
        let obj, bad =
          match f with
          | Json | ReqJson | ReqOut -> (jv f "Assoc" [ kvs ], "expected object")
          | Sx -> (form "Sexp.List" [ kvs ], "expected list")
        in
        wmatch f j [ arm obj build; arm wild (fails f (ti.name ^ ": " ^ bad)) ]
    | [], (_ :: _ as cs), _ -> variant_dec f ~mark ~dec ti j cs
    | _, _, Some t -> dec_app f ~mark ~ps:ti.params dec t j
    | _ -> fails f "abstract"
  in
  form "fn"
    [ atom (fn_name (dec_kind f) ti.name);
      list (param_args ~kind:(dec_kind f) ~ty:(dec_ty f) ~mark ti @ [ ann j (wire f) ]);
      atom ":"; result_ty f (self_ty ti); body ]

(* ---- checks and the impls ---- *)

(* Under of-req-json a body string is request text, and to-req-json writes the same shapes
   back: the first of [string] and [char] that [ty] mentions, if any *)
let rec plain_text (ty : Sexp.t) =
  match ty.node with
  | Atom (Ident, ("string" | "char" as n)) -> Some n
  | List (_, kids) -> List.find_map plain_text kids
  | _ -> None

let req_text_refusals ~deriver tis =
  let refuse at what = diag "expand/derive-unsupported" at ~fixes:[ hint "type it Req.text" ] what in
  List.concat_map
    (fun ti ->
      List.filter_map
        (fun fl ->
          if fl.opaque then None
          else
            Option.map
              (fun n ->
                refuse fl.fsx
                  (Printf.sprintf "under `%s` a %s field is request text: type it `Req.text` or mark it `(opaque)`" deriver n))
              (plain_text fl.fty))
        ti.fields
      @ List.filter_map
          (fun c ->
            Option.map
              (fun n ->
                refuse c.csx
                  (Printf.sprintf "under `%s` a %s argument of constructor %s is request text: type it `Req.text`" deriver n c.cname))
              (List.find_map plain_text c.cargs))
          ti.ctors
      @ match Option.bind ti.alias plain_text with
        | Some n ->
            [ refuse (Option.get ti.alias)
                (Printf.sprintf "under `%s` a %s in type %s is request text: type it `Req.text`" deriver n ti.name) ]
        | None -> [])
    tis

(* expand/derive-key-dup: the wire tags of a variant's constructors (key, else name; the
   Unknown arm takes any tag and has none) are distinct *)
let key_dups f ti = key_dups ~what:"wire tag" ~tag_of ~skip:(is_unknown f) ti

(* a record's live fields (key, else name) are distinct wire keys too; a repeated key reads
   back first-wins natively (Req.member?, List.assoc) and last-wins under melange (JSON.parse), so neither is the
   value written. Opaque fields are neither written nor read. *)
let field_key_dups ti =
  let ctors = List.map (fun fl -> { cname = fl.fname; cargs = []; ckey = Some fl.key; csx = fl.fsx }) (live ti.fields) in
  Derive_util.key_dups ~what:"wire key" ~kind:"fields" ~ctors ~tag_of ti

let check f tis =
  let deriver = deriver_name f in
  match check_no_rows ~deriver tis with
  | _ :: _ as ds -> ds
  | [] ->
      (if is_req f then req_text_refusals ~deriver tis else [])
      @
      List.concat_map
        (fun ti ->
          let opaque_ds =
            List.filter_map
              (fun fl ->
                (* an encoder skips an (opaque) field, so only a decoder needs its default *)
                if fl.opaque && fl.default = None && f <> ReqOut then
                  Some
                    (diag "expand/derive-attr" fl.fsx
                       ~fixes:[ hint "add (default e), the value the decoder supplies" ]
                       (Printf.sprintf "opaque field %s needs (default e)" fl.fname))
                else None)
              ti.fields
          in
          let empty =
            if ti.fields = [] && ti.ctors = [] && ti.alias = None then
              [ diag "expand/derive-unsupported" ti.def ~fixes:[ hint "hand-write the function" ]
                  (Printf.sprintf "`%s` cannot derive for the empty type %s; use a hand-written function" deriver ti.name) ]
            else []
          in
          opaque_ds @ empty @ key_dups f ti @ field_key_dups ti)
        tis

let generate f ~fresh_mark (_ : tyinfo list) ti : ((string * int * Sexp.t) list, Diag.t list) result =
  match check f [ ti ] with
  | _ :: _ as ds -> Error ds
  | [] ->
      let enc =
        if f = ReqJson then []
        else
          let m1 = fresh_mark () in
          [ (fn_name (enc_kind f) ti.name, m1, to_def f ~mark:m1 ti) ]
      in
      let dec =
        if f = ReqOut then []
        else
          let m2 = fresh_mark () in
          [ (fn_name (dec_kind f) ti.name, m2, of_def f ~mark:m2 ti) ]
      in
      Ok (enc @ dec)

let sig_vals f ~name ~params =
  let s = self ~name ~params in
  let pfs g = List.map (fun a -> g f (atom a)) params in
  (if f = ReqJson then [] else [ form "val" [ atom (fn_name (enc_kind f) name); atom ":"; arrow (pfs enc_ty @ [ s ]) (wire f) ] ])
  @ if f = ReqOut then [] else [ form "val" [ atom (fn_name (dec_kind f) name); atom ":"; arrow (pfs dec_ty @ [ wire f ]) (result_ty f s) ] ]

let generate_yojson = generate Json
let generate_sexp = generate Sx
let sig_yojson = sig_vals Json
let sig_sexp = sig_vals Sx
let generate_req_json = generate ReqJson
let sig_req_json = sig_vals ReqJson
let generate_to_req_json = generate ReqOut
let sig_to_req_json = sig_vals ReqOut
