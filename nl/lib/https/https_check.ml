(* The https pass: every application of [Https.origin], [Https.with-header] and
   [Https.with-secret-header] in a typed file. Argument 1 must be a string literal at the call (a bare reference to
   one of the three is non-literal at the head, the Regex_check rule); an origin literal is parsed by
   [Https_origin.parse], the grammar the runtime copies; a header-name literal is lowercased and must be an HTTP
   token that the client does not own. Errors only, phase [https]; it reads [Tast] and never rewrites it. *)

open Tast

let origin_ml = "Nl_rt_https.origin_lit"
let header_ml = "Nl_rt_https.with_header"
let secret_header_ml = "Nl_rt_https.with_secret_header"
let unwrap = Sql_check.unwrap

type target = Origin | Header | Secret_header

let target (e : expr) =
  match Sql_check.prelude_ml e with
  | Some ml when ml = origin_ml -> Some Origin
  | Some ml when ml = header_ml -> Some Header
  | Some ml when ml = secret_header_ml -> Some Secret_header
  | _ -> None

exception Found

let mentions (f : file) =
  try
    List.iter (Infer.iter_expr (fun e -> if target e <> None then raise Found)) (Sql_check.roots f);
    false
  with Found -> true

(* RFC 9110 tchar, the set Nl_rt_web.Wire.is_tchar admits (test_https_check pins the agreement) *)
let is_tchar = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true
  | _ -> false

(* the names the client writes itself, the credential names only Https.with-secret-header may carry, and the
   singleton names the client writes once from its own field (a secret one would be a second field): the tables the
   runtime builders read too (https_origin.ml) *)
let owned_always = Https_origin.owned_plain
let credential = Https_origin.credential_names
let plain_only = Https_origin.plain_only

let fn_name = function Origin -> "Https.origin" | Header -> "Https.with-header" | Secret_header -> "Https.with-secret-header"

let header_problem t s =
  let n = String.lowercase_ascii s in
  if n = "" || not (String.for_all is_tchar n) then Some `Bad
  else if List.mem n owned_always || (t = Header && List.mem n credential) || (t = Secret_header && List.mem n plain_only) then Some (`Owned n)
  else None

let non_literal_origin_message = "the argument of Https.origin must be a string literal at the call: it is checked with the file"
let non_literal_origin_hint = "an origin from configuration goes through Https.origin-of-config?, which returns an option"
let bad_origin_hint = "write https://host or https://host:port with a DNS name: no path, query, userinfo or IP literal"

let non_literal_header_message t = Printf.sprintf "the header name of %s must be a string literal at the call" (fn_name t)
let non_literal_header_hint = "header names are fixed at the call; vary the value, never the name"
let bad_header_hint = "a header name is a token: letters, digits and !#$%&'*+-.^_`|~, never empty"
let owned_hint = "the client writes host, content-length, transfer-encoding, connection and accept-encoding itself"
let credential_hint = "send a credential with Https.with-secret-header or Https.with-bearer"
let plain_only_hint = "content-type and user-agent are not secret: set them with Https.with-header"

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

let non_literal t (e : expr) =
  match t with
  | Origin ->
      Diag.make ~code:"https/non-literal-origin" ~span:e.loc ~path:e.path ~fixes:[ hint non_literal_origin_hint ]
        non_literal_origin_message
  | Header | Secret_header ->
      Diag.make ~code:"https/non-literal-header" ~span:e.loc ~path:e.path ~fixes:[ hint non_literal_header_hint ]
        (non_literal_header_message t)

let literal t (lit : expr) s =
  match t with
  | Origin -> (
      match Https_origin.parse s with
      | Ok _ -> None
      | Error why ->
          Some
            (Diag.make ~code:"https/bad-origin" ~span:lit.loc ~path:lit.path ~fixes:[ hint bad_origin_hint ]
               ("the origin literal is refused: " ^ why)))
  | Header | Secret_header -> (
      match header_problem t s with
      | None -> None
      | Some `Bad ->
          Some
            (Diag.make ~code:"https/bad-header" ~span:lit.loc ~path:lit.path ~fixes:[ hint bad_header_hint ]
               (Printf.sprintf "the header name \"%s\" is not an HTTP token" (Sql_check.clip 40 (String.escaped s))))
      | Some (`Owned n) ->
          let h = if List.mem n credential then credential_hint else if List.mem n plain_only then plain_only_hint else owned_hint in
          Some
            (Diag.make ~code:"https/owned-header" ~span:lit.loc ~path:lit.path ~fixes:[ hint h ]
               (Printf.sprintf "%s may not set the header %s" (fn_name t) n)))

let check_file (f : file) : Diag.t list =
  let acc = ref [] and heads = ref [] in
  let visit (e : expr) =
    match e.e with
    | App (h, args) when target (unwrap h) <> None -> (
        let h = unwrap h in
        heads := h :: !heads;
        let t = Option.get (target h) in
        match args with
        | [] -> acc := non_literal t h :: !acc
        | arg :: _ -> (
            let a = unwrap arg in
            match a.e with
            | Lit (Ast.LString s) -> ( match literal t a s with Some d -> acc := d :: !acc | None -> ())
            | _ -> acc := non_literal t arg :: !acc))
    | Var _ when target e <> None && not (List.memq e !heads) -> acc := non_literal (Option.get (target e)) e :: !acc
    | _ -> ()
  in
  List.iter (Infer.iter_expr visit) (Sql_check.roots f);
  Diag.sort !acc
