(* The lints of 10 §4 over the typed file: the declaration lints (lint/bool-pair, lint/unrefined-int,
   lint/float-time and the others of [decl_lints]), the expression lints of [expr_lints]
   (lint/float-clock among them), lint/ambient-clock (default-on and not suppressible), and the
   (lint-allow NAME "reason") attribute that suppresses one for a declaration. Heuristics, and
   labelled as such: they say "look here", never "wrong". *)

open Tast

let vocabulary =
  [ "qty"; "quantity"; "count"; "price"; "cents"; "amount"; "subtotal"; "tax"; "rate"; "pct"; "percent";
    "discount"; "age"; "limit"; "size"; "len"; "length"; "width"; "height"; "index" ]

(* lint/float-money's own list: not unrefined-int's, which holds width/height/size/rate *)
let money_vocabulary =
  [ "price"; "amount"; "total"; "subtotal"; "cost"; "fee"; "tax"; "balance"; "notional"; "proceeds"; "pnl"; "profit";
    "loss"; "payment"; "paid"; "due"; "cents"; "dollars"; "qty"; "quantity"; "shares" ]

(* lint/float-time's own list: `seconds` and `days` are left out (programs use
   them for physics and civil arithmetic) *)
let time_vocabulary =
  [ "time"; "timestamp"; "ts"; "stamp"; "at"; "created"; "updated"; "modified"; "expires"; "expiry"; "expiration";
    "deadline"; "ttl"; "timeout"; "elapsed"; "started"; "finished"; "since"; "until"; "epoch"; "mtime" ]

let ends_with s suf =
  let n = String.length s and k = String.length suf in
  n >= k && String.sub s (n - k) k = suf

let starts_with s pre =
  let n = String.length s and k = String.length pre in
  n >= k && String.sub s 0 k = pre

let matches_in vocab name =
  let l = String.lowercase_ascii name in
  List.exists (fun w -> l = w || ends_with l ("_" ^ w) || starts_with l (w ^ "_")) vocab

let name_matches = matches_in vocabulary
let money_name_matches = matches_in money_vocabulary
let time_name_matches = matches_in time_vocabulary

(* ---------- declarations and their (lint-allow ..) attributes ---------- *)

let decls (tops : Ast.top list) : lint_decl list =
  let mk lkind lname lloc lpath lallow = { lkind; lname; lloc; lpath; lallow } in
  let sig_items mp items =
    List.filter_map
      (function Ast.SVal (id, _, al, _) -> Some (mk "sigval" (mp @ [ id.name ]) id.loc id.ipath al) | _ -> None)
      items
  in
  let rec go mp tops =
    List.concat_map
      (fun (t : Ast.top) ->
        match t.t with
        | Fn { name; attrs; _ } ->
            [ mk "fn" (mp @ [ name.name ]) t.loc t.path (List.filter_map (function Ast.Lint_allow (n, r) -> Some (n, r) | _ -> None) attrs) ]
        | Val { name; vallow; _ } -> [ mk "val" (mp @ [ name.name ]) t.loc t.path vallow ]
        | Type ds -> List.map (fun (d : Ast.tydecl) -> mk "type" (mp @ [ d.tname.name ]) d.tname.loc d.tname.ipath d.tallow) ds
        | Module { name; sg; body } | Functor { name; sg; body; _ } ->
            let mp' = mp @ [ name.name ] in
            Option.fold ~none:[] ~some:(sig_items mp') sg @ go mp' body
        | Sig { name; items } -> sig_items (if t.path = [ 0 ] then mp else mp @ [ name.name ]) items
        | _ -> [])
      tops
  in
  go [] tops

(* the (lint-allow NAME "reason") attributes of a field (validated by the parser) *)
let field_allows (fl : Ast.field) : (string * string) list =
  List.filter_map
    (fun (a : Sexp.t) ->
      match a.node with
      | List (Paren, [ _; { node = Atom (Ident, n); _ }; { node = Atom (String, r); _ } ]) -> Some (n, r)
      | _ -> None)
    fl.fattrs

(* ---------- written types ---------- *)

let max_alias = 8

let request_modules = [ "Cohttp"; "Cohttp_eio"; "Http"; "Uri"; "Dream"; "Httpaf"; "Piaf"; "Cgi" ]

let rec is_bool aliases depth (t : Ast.ty) =
  match t with
  | TName ([], "bool", []) -> true
  | TRefine (_, t, _) -> is_bool aliases depth t
  | TName ([], n, []) when depth < max_alias -> (
      match List.assoc_opt n aliases with Some a -> is_bool aliases (depth + 1) a | None -> false)
  | _ -> false

(* [t] is the builtin [prim], directly or through local unparameterised aliases. A lowercase alias
   name (every user type in practice) parses as a [TVar], a capitalised one as a [TName]. *)
let rec is_bare_named aliases depth prim (t : Ast.ty) =
  match t with
  | TName ([], n, []) when n = prim -> true
  | TName ([], n, []) | TVar n when depth < max_alias -> (
      match List.assoc_opt n aliases with Some a -> is_bare_named aliases (depth + 1) prim a | None -> false)
  | _ -> false

let is_bare_int aliases depth t = is_bare_named aliases depth "int" t
let is_bare_float aliases depth t = is_bare_named aliases depth "float" t

let rec has_refine aliases depth (t : Ast.ty) =
  match t with
  | TRefine _ -> true
  | TName ([], n, []) when depth < max_alias -> (
      match List.assoc_opt n aliases with Some a -> has_refine aliases (depth + 1) a | None -> false)
  | TName (_, _, args) | TTuple args -> List.exists (has_refine aliases depth) args
  | TSendable t | TResult (t, _) -> has_refine aliases depth t
  | TArrow (args, r) -> List.exists (fun (_, a) -> has_refine aliases depth a) args || has_refine aliases depth r
  | TVar _ -> false

(* ---------- diagnostics ---------- *)

let fix =
  { Diag.title = "replace the bools with one variant whose constructors are the valid combinations (03 §4)";
    applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] }

let states n = if n <= 10 then Printf.sprintf "%d states" (1 lsl n) else Printf.sprintf "2^%d states" n

let shown names =
  let rec take k = function x :: r when k > 0 -> x :: take (k - 1) r | _ -> [] in
  String.concat ", " (take 3 names @ if List.length names > 3 then [ "…" ] else [])

let bool_pair ?(more = []) ~span ~path ~who ~what names =
  let n = List.length names in
  let also = if more = [] then "" else Printf.sprintf " (so do %s)" (String.concat ", " (List.map (Printf.sprintf "`%s`") more)) in
  Diag.make ~code:"lint/bool-pair" ~span ~path ~fixes:[ fix ]
    (Printf.sprintf "`%s` has %d bool %s (%s): %s%s; are they all valid? encode the valid ones as a variant" who n what (shown names)
       (states n) also)

(* the declaration comes first, after the name, so the 200-byte message cap never cuts it *)
let unrefined ~span ~path ~shape name =
  let v = String.make 1 (Char.lowercase_ascii (if name = "" then 'x' else name.[0])) in
  let ex = Printf.sprintf "{%s : int | (and (<= 0 %s) (<= %s 1000000))}" v v v in
  Diag.make ~code:"lint/unrefined-int" ~span ~path
    ~fixes:
      [ { Diag.title = "refine it, e.g. " ^ ex; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] } ]
    (Printf.sprintf "`%s : int` (%s) is unbounded: + and * on it may wrap, so proofs about it fail (06 §2.2); refine it, e.g. `%s`" name
       shape ex)

let float_money ~span ~path ~shape name =
  Diag.make ~code:"lint/float-money" ~span ~path
    ~fixes:
      [ { Diag.title = "use Decimal.ticks, Decimal.cents or Decimal.micros"; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] } ]
    (Printf.sprintf
       "`%s : float` (%s) is a float: money and quantities carry no fact (06 §2.1); use `Decimal.ticks`, `Decimal.cents` or `Decimal.micros`"
       name shape)

let hint title = { Diag.title; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] }

let float_time ~span ~path ~shape ~prim name =
  Diag.make ~code:"lint/float-time" ~span ~path ~fixes:[ hint "use Instant.t (a point) or Duration.t (a length)" ]
    (Printf.sprintf "`%s : %s` (%s) is a bare number: no unit, zone or source; use `Instant.t` (a point) or `Duration.t` (a length)" name prim
       shape)

(* lint/float-time's subject: a bare float or int (through local aliases) named by the time vocabulary;
   where float-money fires (a float with a money name, [paid_at : float]) float-money wins; a
   money-named int ([paid_at : int]) is still float-time's *)
let time_prim aliases n t =
  if not (time_name_matches n) then None
  else if is_bare_float aliases 0 t then (if money_name_matches n then None else Some "float")
  else if is_bare_int aliases 0 t then Some "int"
  else None

(* lint/ambient-clock: the OCaml values that read the host clock *)
let ambient_clocks =
  [ "Unix.time"; "Unix.gettimeofday"; "Unix.localtime"; "Unix.mktime"; "Unix.times"; "Sys.time"; "Ptime_clock.now";
    "Ptime_clock.now_d_ps"; "Ptime_clock.current_tz_offset_s"; "Mtime_clock.now"; "Mtime_clock.elapsed"; "Mtime_clock.counter";
    "Js.Date.now"; "Js.Date.make" ]

(* a target is matched after dropping a leading [Stdlib.] and reading [UnixLabels.] as [Unix.] *)
let normalise_clock_target t =
  let drop p s = if String.starts_with ~prefix:p s then Some (String.sub s (String.length p) (String.length s - String.length p)) else None in
  let t = Option.value (drop "Stdlib." t) ~default:t in
  match drop "UnixLabels." t with Some r -> "Unix." ^ r | None -> t

let is_ambient_clock t = List.mem (normalise_clock_target t) ambient_clocks

(* [s] cut to at most [n] bytes, ending in an ellipsis when cut (never inside a UTF-8 scalar) *)
let clip n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "…"

(* the lint/ambient-clock message, the val name clipped so the whole stays within 160 bytes *)
let ambient_message name target =
  let fixed = String.length "`` binds ``, which reads the host clock, without `(effect ambient)`" in
  Printf.sprintf "`%s` binds `%s`, which reads the host clock, without `(effect ambient)`"
    (clip (max 4 (160 - fixed - String.length target)) name) target

(* a user .nli val's OCaml target: its shim, else the import path plus its name with - read as _ *)
let nli_target imodule name attrs =
  match List.find_map (function Nli.Shim p -> Some (String.trim p) | _ -> None) attrs with
  (* a dotless shim is checked under its import's path (Env.nli_checked_ml_name); a dotted item keeps
     its submodule ([Sys.wall] with shim [time] under Stdlib is [Stdlib.Sys.time]) *)
  | Some p when p <> "" && not (String.contains p '.') ->
      String.concat "." ((imodule :: fst (Env.split_dotted name)) @ [ p ])
  | Some p -> p
  | None -> imodule ^ "." ^ String.map (fun c -> if c = '-' then '_' else c) name

let local_name s = match Str.search_forward (Str.regexp_string "__") s 0 with i -> String.sub s 0 i | exception Not_found -> s

(* ---------- the expression lint pass ---------- *)

(* the declaration whose (lint-allow ..) attributes suppress a lint in a root: the enclosing fn or
   val ([cname] its module path @ name, [callows] its allows by declaration path); a test or
   property body has none *)
type carrier = { ckind : string; cname : string list; callows : (int list * (string * string) list) list }

type ctx = {
  file : file;
  carrier : carrier;
  in_test : bool;
  decl_of : Ty.path -> Ast.tydef option;
  is_template : expr -> bool;
  fire : ?also:(int list * (string * string) list) list -> default_on:bool -> node:expr -> string -> (unit -> Diag.t) -> unit;
  once : string -> expr -> bool;
  locks : locks Lazy.t;
  memo : memo;
  uses_dur_conv : bool Lazy.t;
}

(* per-file facts computed once per analysis and shared by every root's [ctx]:
   the top-level val and fn tables ({!top_table}), and the top-level vals whose body applies
   [Duration.to-ms] or [Duration.to-seconds] (by path, as [scope_of] resolves them).
   [ctx.uses_dur_conv]: the root applies one or names one of those vals (a one-hop binding
   lint/duration-compare follows is in the root or a top-level val, so otherwise it has nothing
   to find) *)
and memo = {
  top_vals : (string list * expr) list Lazy.t;
  top_fns : (string list * expr) list Lazy.t;
  top_sigs : (string list * fn) list Lazy.t;  (* the same-file fns by path *)
  dur_vals : (string list * expr) list Lazy.t;
}

(* the file's lock bodies ({!Lock_walk.bodies}), computed once per analysis; [holder]: the carrier of
   the root that lexically holds each lock call (by path and span); [nested_seen]: the inner lock
   calls lint/nested-lock has reported (or found silent), so one reached from two bodies is decided
   once; [level]: the file's declared lock levels ({!Lock_walk.levels}) *)
and locks = {
  bodies : Lock_walk.body list;
  level : expr -> int option;
  holder : (int list * int * int, carrier) Hashtbl.t;
  nested_seen : (int list * int * int, unit) Hashtbl.t;
}

(* fn bodies and their requires/ensures (module and functor bodies included, derived fns
   excluded), top-level and module-level vals; tests and properties flagged [in_test]; measures,
   invariants, preds and qualifiers are not roots. In source order. *)
(* a val a (derive ..) clause generated (gen's [gen-t]): its body lies in derive/D output, as
   [Contracts.derived] tests a fn's *)
let derived_body site (body : expr) =
  match site body.path with
  | Some (m, _) -> List.exists (fun d -> m = "derive/" ^ d) Derive_util.deriver_names
  | None -> false

let roots ?(site = fun _ -> None) (f : file) : (carrier * expr * bool) list =
  let carrier kind q =
    { ckind = kind; cname = q; callows = List.filter_map (fun d -> if d.lkind = kind && d.lname = q then Some (d.lpath, d.lallow) else None) f.lint_decls }
  in
  let none = { ckind = ""; cname = []; callows = [] } in
  let rec go mp acc tops =
    List.fold_left
      (fun acc t ->
        match t with
        | TFn fs ->
            List.fold_left
              (fun acc (fn : fn) ->
                if Contracts.derived site fn then acc
                else
                  let c = carrier "fn" (mp @ [ fn.name ]) in
                  List.rev_append (List.map (fun e -> (c, e, false)) (fn.body :: List.map snd fn.contracts)) acc)
              acc fs
        | TVal { body; _ } when derived_body site body -> acc
        | TVal { name; body; _ } -> (carrier "val" (mp @ [ name ]), body, false) :: acc
        | TTest (_, body) | TTestIo (_, body) -> (none, body, true) :: acc
        | TProperty p -> List.rev_append (List.map (fun e -> (none, e, true)) (List.map snd p.binds @ [ p.body ])) acc
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) acc body
        | TMeasure _ | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc)
      acc tops
  in
  List.rev (go [] [] f.tops)

(* the prelude .nli files' items with their module paths, parsed once *)
let prelude_items =
  lazy
    (List.filter_map
       (fun (mname, src) ->
         let file = (if mname = "" then "stdlib" else String.uncapitalize_ascii mname) ^ ".nli" in
         match Nli.parse ~prelude:true ~file src with
         | Ok items -> Some ((if mname = "" then [] else [ mname ]), items)
         | Error _ -> None)
       Nli.prelude_files)

(* a dotted .nli item name under the file's module path: (module path, last component) *)
let split_item modpath name =
  match List.rev (String.split_on_char '.' name) with last :: pre -> (modpath @ List.rev pre, last) | [] -> (modpath, name)

let nli_types modpath items =
  List.filter_map
    (function
      | Nli.NType { name; def = Some d; _ } -> let mp, n = split_item modpath name in Some ({ Ty.modpath = mp; name = n }, d)
      | _ -> None)
    items

let prelude_types = lazy (List.concat_map (fun (mp, items) -> nli_types mp items) (Lazy.force prelude_items))

(* the definition of a type path: the file's own declarations (module bodies included), its
   imports' type items, then the prelude's *)
let decl_of (f : file) : Ty.path -> Ast.tydef option =
  let rec local mp tops =
    List.concat_map
      (function
        | TType ds -> List.map (fun (d : Ast.tydecl) -> ({ Ty.modpath = mp; name = d.tname.name }, d.tdef)) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> local (mp @ [ name ]) body
        | _ -> [])
      tops
  in
  let table =
    local [] f.tops @ List.concat_map (fun (i : import) -> nli_types (String.split_on_char '.' i.imodule) i.iitems) f.imports
  in
  fun p -> match List.assoc_opt p table with Some d -> Some d | None -> List.assoc_opt p (Lazy.force prelude_types)

(* a node comes from macro template text when it lies in an expansion whose outermost call's
   source text does not contain its span (driver [locate_at_call]'s test); a macro argument the
   user wrote keeps a span inside the call and is linted *)
let is_template ~site ~call_span (e : expr) =
  match site e.path with
  | Some (_, cp) -> (
      match call_span cp with
      | Some (c : Loc.span) ->
          not (c.file = e.loc.file && c.start.off <= e.loc.start.off && e.loc.stop.off <= c.stop.off)
      | None -> false)
  | None -> false

(* the nl name of a value a [Var] denotes: an imported .nli item's nl path, a prelude item's
   qualified name (recovered from its OCaml name), a user top-level value's module path @ name *)
let prelude_names =
  lazy
    (List.concat_map
       (fun (mp, items) ->
         List.filter_map
           (function
             | Nli.NVal { name; attrs; _ } ->
                 let m, n = split_item mp name in
                 Some (Env.nli_ml_name ~modpath:mp name attrs, (m, String.concat "." (m @ [ n ])))
             | _ -> None)
           items)
       (Lazy.force prelude_items))

let nl_name (e : expr) : string option =
  match e.e with
  | Var { nli = Some { origin = `Import _; vpath; _ }; _ } -> Some (String.concat "." vpath)
  | Var { nli = Some { origin = `Prelude; ml_name; _ }; path; _ } -> (
      let cands = List.filter_map (fun (ml, c) -> if ml = ml_name then Some c else None) (Lazy.force prelude_names) in
      match List.find_opt (fun (m, _) -> m = path) cands with
      | Some (_, n) -> Some n
      | None -> ( match cands with (_, n) :: _ -> Some n | [] -> None))
  | Var { def = Some p; _ } -> Some (String.concat "." p)
  | _ -> None

(* the vals whose [None]/[Error] is a parse failure. The prelude spells Int's and Float's
   [of_string?] (int.nli, float.nli) and has no Bool parser: the list also holds the
   hyphenated spellings, so a val declared under either spelling is covered. *)
let parse_family =
  [ "Int.of-string?"; "Float.of-string?"; "Bool.of-string?"; "Req.to-int?"; "Req.to-bool?"; "Req.json?"; "Secret.of-env?";
    "Int.of_string?"; "Float.of_string?" ]

let in_parse_family name =
  List.mem name parse_family
  || (starts_with name "Decimal.parse-" && ends_with name "?")
  || List.exists (ends_with name) [ "-of-yojson"; "-of-sexp"; "-of-req-json" ]

(* --- lint/shell-argv --- *)

let cons_parts (e : expr) =
  match e.e with
  | App ({ e = Var { nli = Some { origin = `Prelude; ml_name = "::"; _ }; _ }; _ }, [ h; t ]) -> Some (h, t)
  | _ -> None

let is_list_node (e : expr) = match e.e with List _ -> true | _ -> cons_parts e <> None

(* the elements of a list literal or :: chain in order; a tail that is neither is the last element *)
let rec chain (e : expr) = match (e.e, cons_parts e) with List xs, _ -> xs | _, Some (h, t) -> h :: chain t | _ -> [ e ]

let interpreters = [ "sh"; "bash"; "zsh"; "dash"; "ksh"; "ash"; "cmd"; "ruby"; "perl"; "node" ]

let program_name p =
  let b = match List.rev (String.split_on_char '/' p) with b :: _ -> b | [] -> p in
  let b = match List.rev (String.split_on_char '\\' b) with b :: _ -> b | [] -> b in
  let b = String.lowercase_ascii b in
  if ends_with b ".exe" then String.sub b 0 (String.length b - 4) else b

(* "-c" after any program; "-C", "/c", "-e" after a known shell or interpreter *)
let shell_flags (first : expr) =
  match first.e with
  | Lit (LString p) when List.mem (program_name p) interpreters -> [ "-c"; "-C"; "/c"; "-e" ]
  | _ -> [ "-c" ]

let shell_argv ctx (e : expr) =
  if (not ctx.in_test) && is_list_node e && ctx.once "shell-argv" e then begin
    (* an inner node of this chain is the same argv: never linted again *)
    let rec cover (x : expr) =
      match (x.e, cons_parts x) with
      | List _, _ -> ignore (ctx.once "shell-argv" x)
      | _, Some (_, t) -> ignore (ctx.once "shell-argv" x); cover t
      | _ -> ()
    in
    (match cons_parts e with Some (_, t) -> cover t | None -> ());
    match chain e with
    | [] -> ()
    | first :: _ as els ->
        let flags = shell_flags first in
        let rec scan = function
          | ({ e = Lit (LString fl); _ } : expr) :: (next :: _ as rest) ->
              (match next.e with
               | Lit _ -> ()
               | _ when List.mem fl flags ->
                   ctx.fire ~default_on:true ~node:e "shell-argv" (fun () ->
                       Diag.make ~code:"lint/shell-argv" ~span:next.loc ~path:next.path
                         ~fixes:[ hint "pass the command as its own argv list, without a shell" ]
                         (Printf.sprintf
                            "a non-literal argument follows `%s`: the shell parses it; pass the command as its own argv list and no shell, or build it from literals"
                            fl))
               | _ -> ());
              scan rest
          | _ :: rest -> scan rest
          | [] -> ()
        in
        scan els
  end

(* --- lint/secret-literal --- *)

(* anchored prefixes of credential token shapes. A prefix matches only with a token run after
   it ([A-Za-z0-9_-]): at least 8 characters, [AKIA] 16 of [A-Z0-9], [AIza] 35, [SG.] 22 then [.];
   a bare prefix (["sk_live_"], a key-format check) is not a credential *)
let secret_prefixes =
  [ "sk_live_"; "sk_test_"; "rk_live_"; "rk_test_"; "pk_live_"; "AKIA"; "ghp_"; "github_pat_"; "gho_"; "xoxb-"; "xoxp-";
    "xoxa-"; "xoxs-"; "AIza"; "ya29."; "sq0atp-"; "SG." ]

(* substrings anywhere: a PEM block ([secret_begin]), and (case-insensitively) a credential
   assignment ([secret_assignments]) followed by at least 8 value characters, the value ending at
   whitespace or one of & ; , quote, apostrophe (a query string's next parameter is not the value) *)
let secret_begin = "-----BEGIN"
let secret_assignments = [ "password="; "passwd="; "token="; "secret="; "api_key="; "apikey=" ]
let secret_substrings = secret_begin :: secret_assignments

let is_upper_digit c = (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
let is_token c = is_upper_digit c || (c >= 'a' && c <= 'z') || c = '_' || c = '-'

let run_of p s i =
  let n = String.length s in
  let rec go j = if j < n && p s.[j] then go (j + 1) else j - i in
  go i

let find_from s sub i = try Some (Str.search_forward (Str.regexp_string sub) s i) with Not_found -> None

let looks_like_secret s =
  let prefix p =
    starts_with s p
    &&
    let k = String.length p in
    match p with
    | "AKIA" -> run_of is_upper_digit s k >= 16
    | "AIza" -> run_of is_token s k >= 35
    | "SG." ->
        let r = run_of is_token s k in
        r >= 22 && String.length s > k + r && s.[k + r] = '.'
    | _ -> run_of is_token s k >= 8
  in
  let low = String.lowercase_ascii s in
  let assignment kw =
    let rec at i =
      match find_from low kw i with
      | Some j ->
          let k = j + String.length kw in
          run_of (fun c -> not (List.mem c [ ' '; '\t'; '\n'; '\r'; '&'; ';'; ','; '"'; '\'' ])) s k >= 8 || at (j + 1)
      | None -> false
    in
    at 0
  in
  List.exists prefix secret_prefixes
  || find_from s secret_begin 0 <> None
  || List.exists assignment secret_assignments

let secret_literal ctx (e : expr) =
  let fire ~(at : expr) msg =
    ctx.fire ~default_on:true ~node:at "secret-literal" (fun () ->
        Diag.make ~code:"lint/secret-literal" ~span:at.loc ~path:at.path
          ~fixes:[ hint "read the credential with Secret.of-env? at startup" ]
          msg)
  in
  match e.e with
  | App ({ e = Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Secret.of_string"; _ }; _ }; _ }, [ ({ e = Lit (LString _); _ } as l) ]) ->
      if ctx.once "secret-literal" l then fire ~at:e "`Secret.of-string` applied to a literal: a secret in source is not secret"
  | Lit (LString s) when looks_like_secret s && ctx.once "secret-literal" e ->
      fire ~at:e "string literal looks like a credential; read it with `Secret.of-env?` and keep it out of source"
  | _ -> ()

(* --- the default-on semantic lints --- *)

let rec unwrap (e : expr) = match e.e with Coerce (x, _) -> unwrap x | _ -> e

(* the default of a failed parse or catch: a literal, [], a nullary or literal-payload constructor
   (never [None]/[Error]: that propagates), a tuple or record of such *)
let rec literal_value (e : expr) =
  match (unwrap e).e with
  | Lit _ -> true
  | List xs | Tuple xs -> List.for_all literal_value xs
  | Record (fs, _) -> List.for_all (fun (_, x) -> literal_value x) fs
  | Ctor { ml; args; _ } -> ml <> "None" && ml <> "Error" && List.for_all literal_value args
  | _ -> false

(* a call of a prelude/import val: its ml name (when a prelude or import item), nl name and args *)
let call_of (e : expr) =
  match (unwrap e).e with
  | App (({ e = Var _; _ } as f), args) -> Some (f, args)
  | _ -> None

let vinfo (f : expr) = match f.e with Var { nli; _ } -> nli | _ -> None

(* the call an option/result is made by, if it satisfies [pred] on its nl name *)
let producer pred (e : expr) =
  match call_of e with
  | Some (f, _) -> ( match nl_name f with Some n when pred n -> Some n | _ -> None)
  | None -> None

(* a call of a value the emitter wraps ((catch) or (paid n), {!Env.wrapped}): its failure is a result *)
let catch_producer (e : expr) =
  match call_of e with
  | Some (f, _) -> (
      match vinfo f with
      | Some vi when Env.wrapped vi -> Some (Option.value (nl_name f) ~default:vi.ml_name)
      | _ -> None)
  | None -> None

(* [Some (call, default)] for [Option.value x d], [Result.value x d], [Option.fold d f x] *)
let defaulting (e : expr) =
  match call_of e with
  | Some (f, args) -> (
      match (Option.map (fun (vi : Env.value_info) -> vi.ml_name) (vinfo f), args) with
      | Some ("Nl_rt.Option.value" | "Nl_rt.Result.value"), [ x; d ] -> Some (x, d)
      | Some "Nl_rt.Option.fold", [ d; _; x ] -> Some (x, d)
      | _ -> None)
  | None -> None

(* the failure arm of a match on an option/result, with its body: [None], [(Error _)], or a wildcard
   after an [Ok]/[Some] arm *)
let failure_arm (cs : clause list) =
  let fail (c : clause) =
    match c.pat with
    | PCtor (("None" | "Error"), _, _, _, _) -> true
    | PWild | PVar _ -> List.exists (fun (c : clause) -> match c.pat with PCtor (("Some" | "Ok"), _, _, _, _) -> true | _ -> false) cs
    | _ -> false
  in
  List.find_opt (fun (c : clause) -> c.guard = None && fail c) cs

let defaulted_match (e : expr) =
  match (unwrap e).e with
  | Match (s, cs) -> (
      match failure_arm cs with Some c when literal_value c.body -> Some (s, c.body) | _ -> None)
  | _ -> None

let show_default (d : expr) =
  match (unwrap d).e with
  | Lit (LInt n) -> string_of_int n
  | Lit (LString s) -> Printf.sprintf "%S" s
  | Lit (LBool b) -> string_of_bool b
  | Lit (LFloat t) -> t
  | List [] -> "[]"
  | Ctor { ml; _ } -> ml
  | _ -> "a literal"

let parse_message f d =
  Printf.sprintf "a parse failure of `%s` becomes `%s` silently; fail closed: propagate the `None`/`Error` or match it explicitly" f
    (show_default d)

let default_on_parse_failure ctx (e : expr) =
  if not ctx.in_test then begin
    let report ~default_on f d =
      ctx.fire ~default_on ~node:e "default-on-parse-failure" (fun () ->
          Diag.make ~code:"lint/default-on-parse-failure" ~span:e.loc ~path:e.path
            ~fixes:[ hint "propagate the None/Error, or match it and fail" ]
            (parse_message f d))
    in
    match defaulting e with
    | Some (x, d) when literal_value d -> (
        match producer in_parse_family x with Some f -> report ~default_on:true f d | None -> ())
    | Some _ -> ()
    | None -> (
        match defaulted_match e with
        | Some (s, d) -> ( match producer in_parse_family s with Some f -> report ~default_on:false f d | None -> ())
        | None -> ())
  end

let catch_discarded_at_init ctx (e : expr) =
  if (not ctx.in_test) && ctx.carrier.ckind = "val" then begin
    let report f =
      ctx.fire ~default_on:true ~node:e "catch-discarded-at-init" (fun () ->
          Diag.make ~code:"lint/catch-discarded-at-init" ~span:e.loc ~path:e.path
            ~fixes:[ hint "decide at startup: propagate the failure or exit" ]
            (Printf.sprintf "a failure of `%s` at module load is defaulted; decide at startup, not silently" f))
    in
    match defaulting e with
    | Some (x, d) when literal_value d -> Option.iter report (catch_producer x)
    | Some _ -> ()
    | None -> (
        match defaulted_match e with Some (s, _) -> Option.iter report (catch_producer s) | None -> ())
  end

(* a lambda handed to List.filter_map whose body matches a parse-family result and turns the failure arm into None *)
(* The producer: any call returning a [result] (its error is thrown away), or a call returning an [option]
   only when it is parse family (an option-returning filter such as [List.head?] is an idiom) *)
let drop_producer (s : expr) =
  match call_of s with
  | None -> None
  | Some (f, _) -> (
      let name = nl_name f in
      match Ty.repr s.ty with
      | Ty.TCon ({ name = "result"; _ }, _) -> Some (Option.value name ~default:"the call")
      | Ty.TCon ({ name = "option"; _ }, _) -> ( match name with Some n when in_parse_family n -> Some n | _ -> None)
      | _ -> None)

let silent_drop ctx (e : expr) =
  if not ctx.in_test then
    match (match call_of e with Some (f, args) -> Some (vinfo f, args) | None -> None) with
    | Some (Some { ml_name = "List.filter_map" | "Nl_rt.List.filter_map"; _ }, [ { e = Lambda (_, body); _ }; _ ]) ->
        let hit = ref None in
        Infer.iter_expr
          (fun (m : expr) ->
            match m.e with
            | Match (s, cs) when !hit = None -> (
                match (drop_producer s, failure_arm cs) with
                | Some g, Some { body = { e = Ctor { ml = "None"; _ }; _ }; _ } -> hit := Some g
                | _ -> ())
            | _ -> ())
          body;
        Option.iter
          (fun g ->
            ctx.fire ~default_on:true ~node:e "silent-drop" (fun () ->
                Diag.make ~code:"lint/silent-drop" ~span:e.loc ~path:e.path
                  ~fixes:[ hint "collect the errors with List.fold-left, or fail the batch" ]
                  (Printf.sprintf "undecodable elements of `%s` vanish from the list; collect the errors or fail the batch" g)))
          !hit
    | _ -> ()

let vacuous_guard ctx (e : expr) =
  if not ctx.in_test then
    match (match call_of e with Some (f, args) -> Some (f, vinfo f, args) | None -> None) with
    | Some (f, Some { ml_name = "Nl_rt.String.ends_with" | "Nl_rt.String.starts_with" | "Nl_rt.Req.ends_with" | "Nl_rt.Req.starts_with"; _ }, [ _; { e = Lit (LString ""); _ } ]) ->
        let n = Option.value (nl_name f) ~default:"the call" in
        ctx.fire ~default_on:true ~node:e "vacuous-guard" (fun () ->
            Diag.make ~code:"lint/vacuous-guard" ~span:e.loc ~path:e.path
              ~fixes:[ hint "drop the test, or pass the real prefix/suffix" ]
              (Printf.sprintf "`%s` with an empty suffix/prefix always holds" n))
    | _ -> ()

let variant_eq ctx (e : expr) =
  if not ctx.in_test then
    match (match call_of e with Some (f, args) -> Some (vinfo f, args) | None -> None) with
    | Some (Some { ml_name = "=" | "<>"; origin = `Prelude; _ }, [ a; b ]) -> (
        let is_ctor (x : expr) = match (unwrap x).e with Ctor _ -> true | _ -> false in
        if is_ctor a || is_ctor b then
          let ctor = if is_ctor a then a else b in
          match (Ty.repr ctor.ty) with
          | Ty.TCon (p, _) -> (
              match ctx.decl_of p with
              | Some (Ast.Variant (cs, _)) when List.length cs >= 3 ->
                  ctx.fire ~default_on:true ~node:e "variant-eq" (fun () ->
                      Diag.make ~code:"lint/variant-eq" ~span:e.loc ~path:e.path
                        ~fixes:[ hint "use a match that names the other constructors" ]
                        (Printf.sprintf
                           "equality against one constructor of `%s` used as a guard: a `match` names the other constructors" p.name))
              | _ -> ())
          | _ -> ())
    | _ -> ()

(* --- the --strict expression lints --- *)

let is_float_ty (x : expr) = match Ty.repr x.ty with Ty.TCon ({ name = "float"; modpath = []; _ }, []) -> true | _ -> false

let float_eq ctx (e : expr) =
  if not ctx.in_test then
    match call_of e with
    | Some (f, [ a; b ]) when (is_float_ty a || is_float_ty b)
                              && (match vinfo f with
                                  | Some { ml_name = "=" | "<>"; origin = `Prelude; _ } -> true
                                  | _ -> nl_name f = Some "Float.equal") ->
        ctx.fire ~default_on:false ~node:e "float-eq" (fun () ->
            Diag.make ~code:"lint/float-eq" ~span:e.loc ~path:e.path
              ~fixes:[ hint "compare within a scale, or use Decimal" ]
              "float equality is false after arithmetic; compare within a scale or use `Decimal`")
    | _ -> ()

(* [Float.abs (-. a b)] *)
let is_abs_diff (x : expr) =
  match call_of x with
  | Some (f, [ d ]) when nl_name f = Some "Float.abs" -> (
      match call_of d with Some (g, [ _; _ ]) -> nl_name g = Some "-." | _ -> false)
  | _ -> false

let epsilon_compare ctx (e : expr) =
  if not ctx.in_test then
    match call_of e with
    | Some (f, [ a; b ]) -> (
        match vinfo f with
        | Some { ml_name = "<" | "<=" | ">" | ">="; origin = `Prelude; _ } ->
            let lit (x : expr) = match (unwrap x).e with Lit (LFloat _) -> true | _ -> false in
            if (is_abs_diff a && lit b) || (is_abs_diff b && lit a) then
              ctx.fire ~default_on:false ~node:e "epsilon-compare" (fun () ->
                  Diag.make ~code:"lint/epsilon-compare" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "use a Decimal scale instead of an epsilon" ]
                    "float compared within a literal epsilon: `Decimal` scales make this exact")
        | _ -> ())
    | _ -> ()

let wildcard_sum_arm ctx (e : expr) =
  if not ctx.in_test then
    match e.e with
    | Match (s, (_ :: _ :: _ as cs)) -> (
        match Ty.repr s.ty with
        | Ty.TCon (p, _) when not (List.mem p.name [ "option"; "result"; "bool"; "list" ]) -> (
            match ctx.decl_of p with
            | Some (Ast.Variant (ctors, _)) when List.length ctors >= 3
                                               && List.exists (fun (c : clause) -> match c.pat with PWild | PVar _ -> true | _ -> false) cs ->
                ctx.fire ~default_on:false ~node:e "wildcard-sum-arm" (fun () ->
                    Diag.make ~code:"lint/wildcard-sum-arm" ~span:e.loc ~path:e.path
                      ~fixes:[ hint "list the remaining constructors" ]
                      (Printf.sprintf "`_` arm over `%s` swallows a constructor added later; list them" p.name))
            | _ -> ())
        | _ -> ())
    | _ -> ()

let id_named (x : expr) =
  let n = match x.e with Var { ml; _ } -> Some (local_name ml) | Field (_, f, _, _fp) -> Some f | _ -> None in
  match n with
  | Some n -> let l = String.lowercase_ascii n in l = "id" || ends_with l "_id" || ends_with l "-id" || ends_with n "Id"
  | None -> false

let sentinel_zero ctx (e : expr) =
  if not ctx.in_test then
    match call_of e with
    | Some (f, [ a; b ]) -> (
        match vinfo f with
        | Some { ml_name = "=" | "<>"; origin = `Prelude; _ } ->
            let zero (x : expr) = match (unwrap x).e with Lit (LInt 0) -> true | _ -> false in
            let v = if id_named (unwrap a) && zero b then Some a else if id_named (unwrap b) && zero a then Some b else None in
            Option.iter
              (fun (v : expr) ->
                let n = match (unwrap v).e with Var { ml; _ } -> local_name ml | Field (_, f, _, _fp) -> f | _ -> "id" in
                ctx.fire ~default_on:false ~node:e "sentinel-zero" (fun () ->
                    Diag.make ~code:"lint/sentinel-zero" ~span:e.loc ~path:e.path
                      ~fixes:[ hint "use an option for the absent id" ]
                      (Printf.sprintf "`%s = 0` as a sentinel; use an option" n)))
              v
        | _ -> ())
    | _ -> ()

(* the field names a pattern reads *)
let rec pat_fields acc (p : pat) =
  match p with
  | PRecord (fs, _) -> List.iter (fun (f, _, _) -> Hashtbl.replace acc f ()) fs
  | PCtor (_, ps, _, _, names) ->
      Option.iter (List.iter (fun f -> Hashtbl.replace acc f ())) names;
      List.iter (pat_fields acc) ps
  | PList ps | PTuple ps | POr ps -> List.iter (pat_fields acc) ps
  | PCons (a, b) -> pat_fields acc a; pat_fields acc b
  | PAs (p, _) -> pat_fields acc p
  | PWild | PVar _ | PLit _ -> ()

(* the field names an expression node reads, writes through an update, or matches *)
let node_fields acc (e : expr) =
  match e.e with
  | Field (_, f, _, _) | SetField (_, f, _, _) -> Hashtbl.replace acc f ()
  | Update (_, fs, _) -> List.iter (fun (f, _) -> Hashtbl.replace acc f ()) fs
  | Match (_, cs) -> List.iter (fun (c : clause) -> pat_fields acc c.pat) cs
  | Let (bs, _) -> List.iter (fun (p, _) -> pat_fields acc p) bs
  | LetQ { binds; _ } -> List.iter (fun (p, _, _) -> pat_fields acc p) binds
  | _ -> ()

(* --- lint/float-clock: the float-seconds clock calls, --strict, tests exempt --- *)

let float_clocks =
  [ ("Eio.Time.now", "use `Eio.Clock.now` (an `Instant.t`) or `Eio.Mono.now` for elapsed time");
    ("Eio.Time.sleep", "use `Eio.Clock.sleep` (a `Duration.t`)");
    ("Eio.Path.mtime?", "use `Eio.Path.modified?` (an `Instant.t`)");
    ("Eio.Path.mtime", "use `Eio.Path.modified` (an `Instant.t`)") ]

let float_clock ctx (e : expr) =
  if not ctx.in_test then
    match e.e with
    | App (f, _) -> (
        match Option.bind (nl_name f) (fun n -> Option.map (fun r -> (n, r)) (List.assoc_opt n float_clocks)) with
        | Some (n, instead) when ctx.once "float-clock" e ->
            ctx.fire ~default_on:false ~node:e "float-clock" (fun () ->
                Diag.make ~code:"lint/float-clock" ~span:e.loc ~path:e.path ~fixes:[ hint instead ]
                  (Printf.sprintf "`%s` is float seconds; %s" n instead))
        | _ -> ())
    | _ -> ()

(* --- lint/sql-like-param, lint/sql-write-reads: over the literal text of an
   [Sql.read-query] / [Sql.write-query] application (the callee match is [Sql_check]'s; that module
   sits after this one, so the few lines are repeated). Default on; tests are not exempt. --- *)

let rec sql_unwrap (e : expr) = match e.e with Coerce (x, _) | Unsafe (x, _) -> sql_unwrap x | _ -> e

let sql_clip = Sql_lint_text.clip

(* [Some (read, text-literal)] for an application of a query constructor to a literal text *)
let sql_query_app (e : expr) =
  match e.e with
  | App (h, text :: _) -> (
      match (sql_unwrap h).e, (sql_unwrap text).e with
      | Var { nli = Some { origin = `Prelude; ml_name; _ }; _ }, Lit (LString s) when ml_name = "Nl_rt.Sql.read_query" -> Some (true, s)
      | Var { nli = Some { origin = `Prelude; ml_name; _ }; _ }, Lit (LString s) when ml_name = "Nl_rt.Sql.write_query" -> Some (false, s)
      | _ -> None)
  | _ -> None

let sql_like_param ctx (e : expr) =
  match sql_query_app e with
  | Some (_, s) when ctx.once "sql-like-param" e ->
      List.iter
        (fun p ->
          ctx.fire ~default_on:true ~node:e "sql-like-param" (fun () ->
              Diag.make ~code:"lint/sql-like-param" ~span:e.loc ~path:e.path
                ~fixes:[ hint "wrap the value in `Sql.escape-like` and write `escape '\\'` after the pattern" ]
                (Printf.sprintf "`@%s` is a LIKE pattern here: escape it with `Sql.escape-like` and add `escape '\\'`" (sql_clip 60 p))))
        (Sql_text.like_params s)
  | _ -> ()

let sql_write_reads ctx (e : expr) =
  match sql_query_app e with
  | Some (false, s) when String.trim s <> "" && Sql_text.write_keyword s = None && ctx.once "sql-write-reads" e ->
      ctx.fire ~default_on:true ~node:e "sql-write-reads" (fun () ->
          Diag.make ~code:"lint/sql-write-reads" ~span:e.loc ~path:e.path
            ~fixes:[ hint "use `Sql.read-query`" ]
            "this write query has no insert/update/delete: a read belongs in `Sql.read-query`")
  | _ -> ()

(* --- lint/sql-status-write: an inline Sql.write-query or Mssql.write-query literal (a same-file val
   bound to one is the literal in its body; no hops) whose update assigns a status column the where
   clause does not mention outside a subquery. Default on; tests are not exempt. Sql_lint_text holds the
   rule, which nl sql-gen repeats as sql/status-write. --- *)
let sql_status_write ctx (e : expr) =
  let literal =
    match e.e with
    | App (h, text :: _) -> (
        match ((sql_unwrap h).e, (sql_unwrap text).e) with
        | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Sql.write_query"; _ }; _ }, Lit (LString s) -> Some (`Pg, s)
        | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Sql.mssql_write_query"; _ }; _ }, Lit (LString s) -> Some (`Mssql, s)
        | _ -> None)
    | _ -> None
  in
  match literal with
  | Some (dialect, s) -> (
      match Sql_lint_text.status_write dialect s with
      | Some col when ctx.once "sql-status-write" e ->
          ctx.fire ~default_on:true ~node:e "sql-status-write" (fun () ->
              Diag.make ~code:"lint/sql-status-write" ~span:e.loc ~path:e.path
                ~fixes:[ hint (Printf.sprintf "add `and %s = <the status it moves from>` to the where clause; a count of 0 is stale" (sql_clip 40 col)) ]
                (Sql_lint_text.status_write_message col))
      | _ -> ())
  | None -> ()

(* --- lint/ui-wildcard-action, lint/unkeyed-response, lint/ui-impure-update: default on, tests not
   exempt. The roots, the reachability, the action-like types and the global mutable vals are
   [Ui_roots]'s; a file with no [Ui.make] root gets neither of the two root-scoped lints. --- *)

let ui_role_name = function Ui_roots.Init -> "init" | Update -> "update" | View -> "view" | Subs -> "subs"

let ui_inside ctx roles (e : expr) = Ui_roots.inside ctx.file roles ~carrier:ctx.carrier.cname ~path:e.path

(* the action-like type a scrutinee is, or holds as a tuple component *)
let ui_action_head actions (t : Ty.t) =
  let head t = match Ty.repr t with Ty.TCon (p, _) when List.mem p actions -> Some p | _ -> None in
  match Ty.repr t with Ty.TTuple ts -> List.find_map head ts | _ -> head t

let ui_wildcard_action ctx (e : expr) =
  match e.e with
  | Match (s, (_ :: _ as cs)) when Ui_roots.roots ctx.file <> [] -> (
      match (List.nth cs (List.length cs - 1)).pat, (List.nth cs (List.length cs - 1)).guard with
      | (PWild | PVar _), None when ui_inside ctx [ Update ] e -> (
          match ui_action_head (Ui_roots.action_types ctx.file ctx.decl_of) s.ty with
          | Some p when ctx.once "ui-wildcard-action" e ->
              ctx.fire ~default_on:true ~node:e "ui-wildcard-action" (fun () ->
                  Diag.make ~code:"lint/ui-wildcard-action" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "list the remaining constructors" ]
                    (Printf.sprintf "`update` matches `_` on `%s`: an action falls through silently; list the constructors"
                       (clip 60 (Ty.path_to_string p))))
          | _ -> ())
      | _ -> ())
  | _ -> ()

(* what a [Var] denotes at a site, as [scope_of] resolves it. A [Body]/[Top_val] carries the resolver of
   the scope the binding was made in, so a later shadow cannot change its meaning *)
type origin =
  | Body of expr * (expr -> origin)  (* let- or pattern-bound: the bound expression (a match-bound name: its scrutinee) *)
  | Top_val of expr * (expr -> origin)  (* a top-level val: its body *)
  | Opaque_local  (* a fn or lambda parameter, or a binder out of reach: varies per call *)
  | Nonlocal  (* a prelude value, a top-level fn, anything not a local *)

let default_origin (v : expr) = match v.e with Var { def = None; nli = None; _ } -> Opaque_local | _ -> Nonlocal

let max_depth = 3

(* pure prelude values that nonetheless create a mutable cell: never constant *)
let state_creators = [ "Nl_rt.Arr.make"; "Array.of_list" ]

(* a literal, a constructor of constants, a tuple or list of constants, a pure prelude or top-level fn
   applied to constants, or a Var [resolve] traces (to [max_depth] links) to one; an exhausted or
   unresolved chain is not constant *)
let constant_expr ?(resolve = default_origin) (e : expr) =
  let rec go depth resolve (e : expr) =
    let e = sql_unwrap e in
    match e.e with
    | Lit _ -> true
    | Ctor { args; _ } -> List.for_all (go depth resolve) args
    | Tuple xs | List xs -> List.for_all (go depth resolve) xs
    | Var _ when depth > 0 -> ( match resolve e with Body (b, r) | Top_val (b, r) -> go (depth - 1) r b | Opaque_local | Nonlocal -> false)
    | App (h, args) -> head_ok resolve (sql_unwrap h) && List.for_all (go depth resolve) args
    | _ -> false
  and head_ok resolve (h : expr) =
    match h.e with
    | Var { nli = Some vi; pure; _ } -> pure && not (List.mem vi.ml_name state_creators)  (* a prelude value is a pure function *)
    | Var { def = Some _; nli = None; _ } -> resolve h = Nonlocal  (* a top-level fn, not a val *)
    | _ -> false
  in
  go max_depth resolve e

(* the expression mentions a varying local: a parameter, a name bound from one, or a top-level val whose
   body is not constant. Prelude values, constructors and top-level fns are not local; a chain longer
   than [max_depth] is unknown, which counts as not local (silent) *)
let mentions_local ?(resolve = default_origin) (e : expr) =
  let rec go depth resolve (e : expr) =
    let found = ref false in
    Infer.iter_expr
      (fun x ->
        match x.e with
        | Var { nli = None; _ } when not !found -> (
            match resolve x with
            | Opaque_local -> found := true
            | Nonlocal -> ()
            | Body (b, r) -> if depth > 0 && go (depth - 1) r b then found := true
            | Top_val (b, r) -> if depth > 0 && not (constant_expr ~resolve:r b) then found := true)
        | _ -> ())
      e;
    !found
  in
  go max_depth resolve e

let rec pat_vars = function
  | PVar n -> [ n ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, n) -> n :: pat_vars p
  | PWild | PLit _ -> []

(* the file's top-level bindings that [pick] names in a top (a val, the fns of a group), by path through
   modules and functors, the last made first *)
let top_table (file : file) (pick : top -> (string * 'a) list) : (string list * 'a) list =
  let tbl = ref [] in
  let rec tops mp ts =
    List.iter
      (function
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> tops (mp @ [ name ]) body
        | t -> List.iter (fun (n, b) -> tbl := (mp @ [ n ], b) :: !tbl) (pick t))
      ts
  in
  tops [] file.tops;
  !tbl

(* [d]'s body in [tbl]; a path may carry the file's module name *)
let top_lookup ctx tbl d =
  match List.assoc_opt d tbl with
  | Some b -> Some b
  | None -> ( match d with m :: r when m = ctx.file.module_name -> List.assoc_opt r tbl | _ -> None)

(* [scope_of ctx e]: how a [Var] at the node [e] resolves, by the bindings in scope at [e] (lets, match
   arms, lambda and letrec parameters shadow outer names); a local name not bound in scope there is a
   parameter of the enclosing fn *)
let scope_of ctx (e : expr) : expr -> origin =
  let vals = Lazy.force ctx.memo.top_vals in
  let rec resolve_in env (v : expr) =
    match v.e with
    | Var { def = Some d; _ } -> (
        match top_lookup ctx vals d with
        | Some { e = Lambda _; _ } | None -> Nonlocal
        | Some b -> Top_val (b, resolve_in []))
    | Var { def = None; nli = None; ml; _ } -> ( match List.assoc_opt ml env with Some o -> o | None -> Opaque_local)
    | _ -> Nonlocal
  in
  let bind p o env = List.fold_left (fun env n -> (n, o) :: env) env (pat_vars p) in
  (* a tuple pattern over a syntactic tuple binds each component to its own
     sub-expression; any other destructuring binds every name to the whole right-hand side *)
  let rec bind_rhs p (r : expr) res env =
    match (p, (sql_unwrap r).e) with
    | PTuple ps, Tuple xs when List.length ps = List.length xs -> List.fold_left2 (fun env p x -> bind_rhs p x res env) env ps xs
    | _ -> bind p (Body (r, res)) env
  in
  let rec walk env (x : expr) : (string * origin) list option =
    if x == e then Some env
    else
      let first = List.fold_left (fun acc f -> match acc with Some _ -> acc | None -> f ()) None in
      match x.e with
      | Lambda (ps, b) -> walk (List.fold_left (fun env (n, _) -> (n, Opaque_local) :: env) env ps) b
      | Let (bs, body) ->
          let env = ref env and hit = ref None in
          List.iter
            (fun (p, r) ->
              if !hit = None then (hit := walk !env r; env := bind_rhs p r (resolve_in !env) !env))
            bs;
          if !hit <> None then !hit else walk !env body
      | LetQ { binds; body; _ } ->
          let env = ref env and hit = ref None in
          List.iter (fun (p, r, _) -> if !hit = None then (hit := walk !env r; env := bind_rhs p r (resolve_in !env) !env)) binds;
          if !hit <> None then !hit else walk !env body
      | Letrec (bs, body) ->
          let env1 = List.fold_left (fun env (n, _, _, _) -> (n, Opaque_local) :: env) env bs in
          first
            ((fun () -> walk env1 body)
            :: List.map (fun (_, ps, _, b) () -> walk (List.fold_left (fun env (n, _) -> (n, Opaque_local) :: env) env1 ps) b) bs)
      | Match (s, cs) ->
          first
            ((fun () -> walk env s)
            :: List.concat_map
                 (fun (c : clause) ->
                   let env' = bind c.pat (Body (s, resolve_in env)) env in
                   [ (fun () -> Option.bind c.guard (walk env')); (fun () -> walk env' c.body) ])
                 cs)
      | Parallel { pool; binds; body } ->
          first
            ((fun () -> walk env pool)
            :: (fun () -> walk (List.fold_left (fun env (n, r) -> (n, Body (r, resolve_in env)) :: env) env binds) body)
            :: List.map (fun (_, r) () -> walk env r) binds)
      | _ -> first (List.map (fun c () -> walk env c) (Total.children x))
  in
  let env =
    let r = ref [] in
    (try
       List.iter (fun (_, root, _) -> match walk [] root with Some env -> r := env; raise Exit | None -> ()) (roots ctx.file)
     with Exit -> ());
    !r
  in
  resolve_in env

let strip_mark ml =
  let n = String.length ml in
  let rec f i = if i + 1 >= n then ml else if ml.[i] = '_' && ml.[i + 1] = '_' then String.sub ml 0 i else f (i + 1) in
  f 1

(* the key as written, compactly, for the message *)
let rec key_text (e : expr) =
  let dash = String.map (fun c -> if c = '_' then '-' else c) in
  match (sql_unwrap e).e with
  | Lit (LInt n) -> string_of_int n
  | Lit (LString s) -> Printf.sprintf "%S" s
  | Lit (LBool b) -> string_of_bool b
  | Lit (LFloat t) -> t
  | Lit (LChar c) -> Printf.sprintf "%C" c
  | Lit LUnit -> "()"
  | Ctor { ml; args = []; _ } -> dash ml
  | Ctor { ml; args; _ } -> "(" ^ String.concat " " (dash ml :: List.map key_text args) ^ ")"
  | Tuple xs -> "(" ^ String.concat " " ("tuple" :: List.map key_text xs) ^ ")"
  | List xs -> "[" ^ String.concat " " (List.map key_text xs) ^ "]"
  | Var { ml; _ } -> dash (strip_mark ml)
  | _ -> "…"

(* a [Ui.load] or [Ui.fetch] call: which, and its key and request arguments *)
let ui_request_site (h : expr) args =
  match (sql_unwrap h).e with
  | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Ui.load"; _ }; _ } -> Some (`Load, List.nth_opt args 1, List.nth_opt args 2)
  | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Ui.fetch"; _ }; _ } -> Some (`Fetch, List.nth_opt args 0, List.nth_opt args 1)
  | _ -> None

let unkeyed_response ctx (e : expr) =
  match e.e with
  | App (h, args) -> (
      let load = ref false in
      let key, req =
        match ui_request_site h args with
        | Some (`Load, k, r) -> load := true; (k, r)
        | Some (`Fetch, k, _) -> (k, None)
        | None -> (None, None)
      in
      (* by the key's type, so a unit variable or a let-bound () counts *)
      let unit_key (k : expr) = match ((sql_unwrap k).e, Ty.repr k.ty) with Lit LUnit, _ | _, Ty.TCon ({ modpath = []; name = "unit" }, []) -> true | _ -> false in
      let resolve = lazy (scope_of ctx e) in
      let hint_ = [ hint "key the request by what it depends on" ] in
      match key with
      | Some k when unit_key k && ctx.once "unkeyed-response" e ->
          ctx.fire ~default_on:true ~node:e "unkeyed-response" (fun () ->
              Diag.make ~code:"lint/unkeyed-response" ~span:e.loc ~path:e.path ~fixes:hint_
                "key `()`: a late response cannot be told from a current one; key the request by what it depends on (an id, a range, the query)")
      | Some k when !load && (match req with Some r -> constant_expr ~resolve:(Lazy.force resolve) k && mentions_local ~resolve:(Lazy.force resolve) r | None -> false) && ctx.once "unkeyed-response" e ->
          ctx.fire ~default_on:true ~node:e "unkeyed-response" (fun () ->
              Diag.make ~code:"lint/unkeyed-response" ~span:e.loc ~path:e.path ~fixes:hint_
                (Printf.sprintf "key `%s` is a constant: a late response cannot be told from a current one; key the request by what it depends on (an id, a range, the query)"
                   (clip 20 (key_text k))))
      | _ -> ())
  | _ -> ()

(* --- lint/sql-blind-write: [Sql.exec] of a query whose text is a bare insert/update/delete/merge
   ([Sql_text.counted]) drops the row count. The text is known from an inline [Sql.write-query] literal,
   a same-file top-level val whose body is one (followed as [Sql_check]'s [sql/no-count] follows it), or
   an .nli val marked [(countable)] (nl sql-gen writes it), and the query's row type is [unit] (10 §4).
   Default on; tests are not exempt; anything else (a parameter, a [returning] text, DDL, [call]) is
   silent. --- *)

(* the Mssql twin keys on [Nl_rt_mssql.exec]; its literal is an [Mssql.write-query] or
   [batch-query] judged by [Sql_text.tsql_counted] *)
let mssql_write_app (e : expr) =
  match e.e with
  | App (h, text :: _) -> (
      match (sql_unwrap h).e, (sql_unwrap text).e with
      | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt.Sql.mssql_write_query" | "Nl_rt.Sql.mssql_batch_query" | "Nl_rt.Sql.mssql_read_batch_query" | "Nl_rt.Sql.mssql_read_flat_query"; _ }; _ }, Lit (LString s) -> Some s
      | _ -> None)
  | _ -> None

let sql_blind_write ctx (e : expr) =
  match e.e with
  | App (h, _ :: q :: _) -> (
      let dialect = match (sql_unwrap h).e with
        | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt_sql.exec"; _ }; _ } -> Some `Pg
        | Var { nli = Some { origin = `Prelude; ml_name = "Nl_rt_mssql.exec"; _ }; _ } -> Some `Mssql
        | _ -> None
      in
      match dialect with
      | Some dialect ->
          let vals = Lazy.force ctx.memo.top_vals in
          let rec countable depth (q : expr) =
            let q = sql_unwrap q in
            (* the literal's verdict, by the dialect's own constructor and lexer *)
            let literal =
              match dialect with
              | `Pg -> ( match sql_query_app q with Some (false, s) -> Some (Sql_text.counted s) | _ -> None)
              | `Mssql -> Option.map Sql_text.tsql_counted (mssql_write_app q)
            in
            match (literal, q.e) with
            | Some b, _ -> b
            | None, Var { nli = Some vi; _ } -> Env.countable vi
            | None, Var { def = Some d; nli = None; _ } when depth > 0 -> (
                match top_lookup ctx vals d with Some b -> countable (depth - 1) b | None -> false)
            | _ -> false
          in
          (* 10 §4: only a query of type (Sql.query _ unit (Sql.write _)) (or its Mssql twin); a hand-written row
             decoder has no count to lose, and exec-count would not take it *)
          let unit_rows =
            match Ty.repr q.ty with
            | Ty.TCon ({ modpath = [ ("Sql" | "Mssql") ]; name = "query" }, [ _; r; _ ]) -> (
                match Ty.repr r with Ty.TCon ({ modpath = []; name = "unit" }, []) -> true | _ -> false)
            | _ -> false
          in
          if unit_rows && countable 3 q && ctx.once "sql-blind-write" e then
            if dialect = `Pg then
              ctx.fire ~default_on:true ~node:e "sql-blind-write" (fun () ->
                  Diag.make ~code:"lint/sql-blind-write" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "use `Sql.exec-count`, or add `returning` and count the rows" ]
                    "`exec` of a bare write discards the row count; use `Sql.exec-count`, or add `returning` and count the rows")
            else
              ctx.fire ~default_on:true ~node:e "sql-blind-write" (fun () ->
                  Diag.make ~code:"lint/sql-blind-write" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "use `Mssql.exec-count`, or add `output` and count the rows" ]
                    "`exec` of a bare write discards the row count; use `Mssql.exec-count`, or add `output` and count the rows")
      | None -> ())
  | _ -> ()

(* --- lint/unkeyed-write: a non-Get request through [Ui.load] or [Ui.fetch] with no Idempotency-Key
   header. The request is walked abstractly: a [Var] follows [scope_of] to its binding, a call of a
   top-level fn of this file is inlined one level with its parameters as Unknown leaves, anything else is
   Unknown; an Unknown method or header is silent. --- *)

type request_shape = { meth : [ `Known of string | `Unknown ]; idem : [ `Yes | `No | `Unknown ] }

let unknown_shape = { meth = `Unknown; idem = `Unknown }

(* the body of the top-level fn [d] names, in this file *)
let top_fn_body ctx d = top_lookup ctx (Lazy.force ctx.memo.top_fns) d

let request_shape ctx ~resolve (e : expr) =
  let rec go ~inlined depth resolve (e : expr) =
    let e = sql_unwrap e in
    let go' = go ~inlined depth resolve in
    match e.e with
    | Var { nli = None; _ } when depth > 0 -> (
        match resolve e with Body (b, r) | Top_val (b, r) -> go ~inlined (depth - 1) r b | Opaque_local | Nonlocal -> unknown_shape)
    | App (h, args) -> (
        match ((sql_unwrap h).e, args) with
        | Var { nli = Some { origin = `Prelude; ml_name; _ }; _ }, _ -> (
            match (ml_name, args) with
            | "Nl_rt.Ui.request", [ _ ] -> { meth = `Known "Get"; idem = `No }
            | "Nl_rt.Ui.with_method", [ m; r ] ->
                let meth =
                  match (sql_unwrap m).e with
                  | Ctor { ml; args = []; _ } -> `Known (match String.rindex_opt ml '.' with Some i -> String.sub ml (i + 1) (String.length ml - i - 1) | None -> ml)
                  | _ -> `Unknown
                in
                { (go' r) with meth }
            | "Nl_rt.Ui.with_header", [ name; _; r ] -> (
                let s = go' r in
                match (sql_unwrap name).e with
                | Lit (LString n) when String.lowercase_ascii n = "idempotency-key" -> { s with idem = `Yes }
                | Lit (LString _) -> s
                | _ -> { s with idem = (if s.idem = `Yes then `Yes else `Unknown) })
            | ("Nl_rt.Ui.with_body" | "Nl_rt.Ui.with_timeout_ms"), [ _; r ] -> go' r
            | _ -> unknown_shape)
        | Var { def = Some d; nli = None; _ }, _ when (not inlined) && (match resolve h with Nonlocal -> true | _ -> false) -> (
            (* one level into a same-file top-level fn: its parameters are Unknown leaves *)
            match top_fn_body ctx d with
            | Some b -> go ~inlined:true depth (fun _ -> Opaque_local) b
            | None -> unknown_shape)
        | _ -> unknown_shape)
    | _ -> unknown_shape
  in
  go ~inlined:false max_depth resolve e

let unkeyed_write ctx (e : expr) =
  match e.e with
  | App (h, args) -> (
      let site, req =
        match ui_request_site h args with
        | Some (`Load, _, r) -> ("Ui.load", r)
        | Some (`Fetch, _, r) -> ("Ui.fetch", r)
        | None -> ("", None)
      in
      match req with
      | Some r -> (
          match request_shape ctx ~resolve:(scope_of ctx e) r with
          | { meth = `Known (("Post" | "Put" | "Patch" | "Delete") as m); idem = `No } when ctx.once "unkeyed-write" e ->
              ctx.fire ~default_on:true ~node:e "unkeyed-write" (fun () ->
                  Diag.make ~code:"lint/unkeyed-write" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "send an Idempotency-Key header (03 §4.11)" ]
                    (Printf.sprintf
                       "`%s` through `%s` without an `Idempotency-Key` header: a retried request repeats the write; add `(Ui.with-header \"Idempotency-Key\" key r)`"
                       m site))
          | _ -> ())
      | None -> ())
  | _ -> ()

(* --- lint/duration-compare: a [Duration.to-ms] or [Duration.to-seconds] result compared directly. The
   int is 32 bits under melange, so a long duration wraps and the comparison lies. --- *)

(* [x] applies [Duration.to-ms] or [Duration.to-seconds]: which, and why it lies *)
let dur_conv_direct (x : expr) =
  match call_of (unwrap x) with
  | Some (g, [ _ ]) -> (
      match vinfo g with
      | Some { ml_name = "Nl_rt.Time.duration_to_ms"; _ } -> Some ("Duration.to-ms", "wraps at 2^31 ms")
      | Some { ml_name = "Nl_rt.Time.duration_to_seconds"; _ } -> Some ("Duration.to-seconds", "wraps after about 68 years")
      | _ -> None)
  | _ -> None

(* [e] applies one of them *)
let uses_dur_conv (e : expr) =
  let found = ref false in
  Infer.iter_expr (fun x -> if (not !found) && dur_conv_direct x <> None then found := true) e;
  !found

(* [e] applies one of them, or names a top-level val of [f] in [dur_vals] (whose body
   does), looked up as [top_lookup] does *)
let root_uses_dur_conv (f : file) dur_vals (e : expr) =
  uses_dur_conv e
  || dur_vals <> []
     &&
     let found = ref false in
     Infer.iter_expr
       (fun x ->
         match x.e with
         | Var { def = Some d; _ } when not !found ->
             let hit d = List.mem_assoc d dur_vals in
             if hit d || (match d with m :: r when m = f.module_name -> hit r | _ -> false) then found := true
         | _ -> ())
       e;
     !found

let duration_compare ctx (e : expr) =
  match call_of e with
  | Some (f, [ a; b ]) when Lazy.force ctx.uses_dur_conv -> (
      match vinfo f with
      | Some { ml_name = "=" | "<>" | "<" | "<=" | ">" | ">="; origin = `Prelude; _ } -> (
          let direct = dur_conv_direct in
          (* one hop: a local bound to such an application (a param or unknown origin stays silent);
             one resolver for both operands *)
          let resolve = lazy (scope_of ctx e) in
          let conv (x : expr) =
            match direct x with
            | Some c -> Some c
            | None -> (
                match (unwrap x).e with
                | Var { nli = None; _ } -> (
                    match Lazy.force resolve (unwrap x) with Body (b, _) | Top_val (b, _) -> direct b | Opaque_local | Nonlocal -> None)
                | _ -> None)
          in
          match (match conv a with Some c -> Some c | None -> conv b) with
          | Some (name, why) when ctx.once "duration-compare" e ->
              ctx.fire ~default_on:true ~node:e "duration-compare" (fun () ->
                  Diag.make ~code:"lint/duration-compare" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "compare Durations with Duration.shorter?, or use Instant.within?" ]
                    (Printf.sprintf "comparing `%s` with a number %s under melange and ignores sign; use `Duration.shorter?` or `Instant.within?`" name why))
          | _ -> ())
      | _ -> ())
  | _ -> ()

(* what a root captures, reported at the [Ui.make] call: a lambda root's free local
   or a partial root's argument of a capability or mutable type *)
let ui_captures ctx (e : expr) =
  match e.e with
  | App (h, _) when Ui_roots.is_make h ->
      List.iter
        (fun (r : Ui_roots.root) ->
          if r.call.path = e.path && r.call.loc = e.loc then
            List.iter
              (fun (name, (x : expr)) ->
                let name = match x.e with Var { def = None; nli = None; ml; _ } -> local_name ml | _ -> Option.value (nl_name x) ~default:name in
                if Ui_roots.mutable_ty ctx.file x.ty && ctx.once ("ui-impure-update " ^ name) { x with path = []; loc = Loc.dummy } then
                  ctx.fire ~default_on:true ~node:x "ui-impure-update" (fun () ->
                      Diag.make ~code:"lint/ui-impure-update" ~span:x.loc ~path:x.path
                        ~fixes:[ hint "keep the state in the world; do IO through a `Ui.fx` effect" ]
                        (Printf.sprintf "`%s` captures `%s` : %s, so it can do IO outside the runtime; pass what it needs through the world or an effect"
                           (ui_role_name r.role) (clip 16 name) (clip 40 (Ty.to_string x.ty)))))
              r.captures)
        (Ui_roots.roots ctx.file)
  | _ -> ()

(* a [Ui.make] argument the root lints cannot see *)
let ui_update_root ctx (e : expr) =
  List.iter
    (fun (role, (a : expr)) ->
      let role = ui_role_name role in
      if ctx.once ("ui-update-root " ^ role) e then
        ctx.fire ~default_on:true ~node:a "ui-update-root" (fun () ->
            Diag.make ~code:"lint/ui-update-root" ~span:a.loc ~path:a.path
              ~fixes:[ hint "bind it at top level, or pass a lambda" ]
              (Printf.sprintf "`~%s` is not a top-level function or a lambda, so the UI lints cannot see it; bind it at top level" role)))
    (Ui_roots.unseen e)

let ui_impure_update ctx (e : expr) =
  ui_captures ctx e;
  match e.e with
  | Var { def; nli; _ } when Ui_roots.roots ctx.file <> [] -> (
      let hit =
        match (def, nli) with
        | Some p, _ when Ui_roots.global_mutable ctx.file p -> Some (`Global, String.concat "." p)
        | _, Some vi when List.mem Nli.Effect_ambient vi.attrs -> Some (`Ambient, Option.value (nl_name e) ~default:vi.ml_name)
        (* an imported .nli val of a capability or mutable type *)
        | _, Some ({ origin = `Import _; _ } as vi) when Ui_roots.mutable_ty ctx.file e.ty ->
            Some (`Global, Option.value (nl_name e) ~default:vi.ml_name)
        | _ -> None
      in
      match hit with
      | Some (kind, name) -> (
          match List.find_opt (fun r -> ui_inside ctx [ r ] e) [ Ui_roots.Update; View; Subs ] with
          (* once per (carrier, val): the key ignores the node's own path and span *)
          | Some role when ctx.once ("ui-impure-update " ^ name) { e with path = []; loc = Loc.dummy } ->
              let role = ui_role_name role and name = clip 50 name in
              ctx.fire ~default_on:true ~node:e "ui-impure-update" (fun () ->
                  Diag.make ~code:"lint/ui-impure-update" ~span:e.loc ~path:e.path
                    ~fixes:[ hint "keep the state in the world; do IO through a `Ui.fx` effect" ]
                    (match kind with
                     | `Global -> Printf.sprintf "`%s` reaches the global mutable `%s`: keep the state in the world" role name
                     | `Ambient -> Printf.sprintf "`%s` calls the ambient `%s`: perform IO through a `Ui.fx` effect" role name))
          | _ -> ())
      | None -> ())
  | _ -> ()

(* ---------- unbounded state ---------- *)

(* a container that grows with its input: Hashtbl.t, Buffer.t, or a ref to a list; reached through
   mutex, atomic, ref, tuples, a user record (expanded one level) and aliases (max_alias deep). The
   prelude's opaque types (Bounded.*, Stream.t, Lazy.t) have no definition to expand, so none shows a Hashtbl. *)
(* the traversal of a module-level value's type for a container (through mutex, atomic and ref, tuples, type
   arguments, aliases and one level of record fields); [leaf_ty]/[leaf_ast] decide a container head with its
   arguments (default: any Hashtbl.t or Buffer.t), [ref_list] whether a (ref (list ..)) counts *)
let container_walk ?leaf_ty ?leaf_ast ?(ref_list = true) ~(decl_of : Ty.path -> Ast.tydef option) (t : Ty.t) =
  let grows_path (p : Ty.path) =
    match (p.modpath, p.name) with ([ "Hashtbl" ] | [ "Buffer" ]), "t" -> true | _ -> false
  in
  let leaf_ty = match leaf_ty with Some f -> f | None -> fun p _ -> grows_path p in
  let leaf_ast = match leaf_ast with Some f -> f | None -> fun p _ -> grows_path p in
  let rec ast ~rec_ok depth (t : Ast.ty) =
    match t with
    | TName ([], ("mutex" | "atomic"), [ a ]) -> ast ~rec_ok depth a
    | TName ([], "ref", [ TName ([], "list", _) ]) when ref_list -> true
    | TName ([], "ref", [ a ]) -> ast ~rec_ok depth a
    | TName (mp, n, args) -> (
        leaf_ast { Ty.modpath = mp; name = n } args
        || List.exists (ast ~rec_ok depth) args
        || (args = [] && depth < max_alias && alias ~rec_ok depth { Ty.modpath = mp; name = n }))
    | TVar n when depth < max_alias -> alias ~rec_ok depth { Ty.modpath = []; name = n }
    | TTuple ts -> List.exists (ast ~rec_ok depth) ts
    | TRefine (_, a, _) | TSendable a -> ast ~rec_ok depth a
    | TVar _ | TArrow _ | TResult _ -> false
  and alias ~rec_ok depth p =
    match decl_of p with
    | Some (Ast.Alias a) -> ast ~rec_ok (depth + 1) a
    | Some (Ast.Record fs) when rec_ok -> List.exists (fun (fl : Ast.field) -> ast ~rec_ok:false (depth + 1) fl.fty) fs
    | _ -> false
  in
  let rec go ~rec_ok depth (t : Ty.t) =
    match Ty.repr t with
    | TCon (p, args) when leaf_ty p args -> true
    | TCon ({ modpath = []; name = "ref" }, [ a ]) -> (
        match Ty.repr a with TCon ({ modpath = []; name = "list" }, _) when ref_list -> true | _ -> go ~rec_ok depth a)
    | TCon ({ modpath = []; name = "mutex" | "atomic" }, [ a ]) -> go ~rec_ok depth a
    | TCon (p, args) -> List.exists (go ~rec_ok depth) args || (depth < max_alias && alias ~rec_ok depth p)
    | TTuple ts -> List.exists (go ~rec_ok depth) ts
    | _ -> false
  in
  go ~rec_ok:true 0 t

let growing_container ~decl_of t = container_walk ~decl_of t

let unbounded_global_table ctx (root : expr) =
  if (not ctx.in_test) && ctx.carrier.ckind = "val" && growing_container ~decl_of:ctx.decl_of root.ty then
    ctx.fire ~default_on:true ~node:root "unbounded-global-table" (fun () ->
        Diag.make ~code:"lint/unbounded-global-table" ~span:root.loc ~path:root.path
          ~fixes:[ hint "use Bounded.Cache or Bounded.Queue" ]
          "a module-level table with no bound grows with the input; use Bounded.Cache or Bounded.Queue, \
           or (lint-allow unbounded-global-table \"why it is bounded\")")

(* the arrow labels of a callee's type, aligned with an application's arguments *)
let rec arrow_labels t = match Ty.repr t with Ty.TArrow (l, _, r) -> l :: arrow_labels r | _ -> []

let unbounded_read ctx (e : expr) =
  match e.e with
  | App (f, args) ->
      let labels = arrow_labels f.ty in
      List.iteri
        (fun i (a : expr) ->
          match List.nth_opt labels i with
          | Some (Ty.Labelled l) when List.mem l [ "max"; "max_size"; "limit"; "cap" ] && nl_name (unwrap a) = Some "Int.max_int" ->
              ctx.fire ~default_on:true ~node:a "unbounded-read" (fun () ->
                  Diag.make ~code:"lint/unbounded-read" ~span:a.loc ~path:a.path
                    ~fixes:[ hint "pass a real bound" ]
                    (Printf.sprintf "an unbounded read: `Int.max_int` at ~%s; pass a real bound" l))
          | _ -> ())
        args
  | _ -> ()

(* a key of type Req.text, directly, in a tuple component or in a record field one level deep *)
let req_text_path (p : Ty.path) = p.modpath = [ "Req" ] && p.name = "text"

(* the written form of a key: Req.text directly or in a tuple component, through aliases (bounded) *)
let ast_mentions_req_text ~decl_of (t : Ast.ty) =
  let rec ast depth (t : Ast.ty) =
    match t with
    | TName (mp, n, []) -> (
        req_text_path { Ty.modpath = mp; name = n }
        || depth < max_alias
           && match decl_of { Ty.modpath = mp; name = n } with Some (Ast.Alias a) -> ast (depth + 1) a | _ -> false)
    | TVar n when depth < max_alias -> (
        match decl_of { Ty.modpath = []; name = n } with Some (Ast.Alias a) -> ast (depth + 1) a | _ -> false)
    | TTuple ts -> List.exists (ast depth) ts
    | TRefine (_, a, _) | TSendable a -> ast depth a
    | _ -> false
  in
  ast 0 t

let mentions_req_text ~decl_of (t : Ty.t) =
  let is_text = req_text_path in
  let ast = ast_mentions_req_text ~decl_of in
  let rec go ~rec_ok t =
    match Ty.repr t with
    | TCon (p, _) when is_text p -> true
    | TTuple ts -> List.exists (go ~rec_ok) ts
    | TCon (p, _) when rec_ok -> (
        match decl_of p with Some (Ast.Record fs) -> List.exists (fun (fl : Ast.field) -> ast fl.fty) fs | _ -> false)
    | _ -> false
  in
  go ~rec_ok:true t

(* a module-level value's type holds a Hashtbl.t whose key mentions Req.text, found by growing_container's
   traversal (mutex, atomic, ref, tuples, type arguments, aliases, one level of record fields) *)
let request_keyed_ty ~decl_of (t : Ty.t) =
  let is_tbl (p : Ty.path) = p.modpath = [ "Hashtbl" ] && p.name = "t" in
  container_walk ~ref_list:false ~decl_of
    ~leaf_ty:(fun p args -> is_tbl p && match args with k :: _ -> mentions_req_text ~decl_of k | [] -> false)
    ~leaf_ast:(fun p args -> is_tbl p && match args with k :: _ -> ast_mentions_req_text ~decl_of k | [] -> false)
    t

(* the table argument names a top-level val of this file whose type is request-keyed: reported (or allowed)
   at that val already, so the call site stays silent (one warning, one allow) *)
let names_request_keyed_global ctx (tbl : expr) =
  match (unwrap tbl).e with
  | Var { def = Some d; _ } -> (
      let vals = Lazy.force ctx.memo.top_vals in
      let find d = List.assoc_opt d vals in
      let body = match find d with Some b -> Some b | None -> (match d with m :: r when m = ctx.file.module_name -> find r | _ -> None) in
      match body with Some b -> request_keyed_ty ~decl_of:ctx.decl_of b.ty | None -> false)
  | _ -> false

let request_keyed_table ctx (e : expr) =
  match e.e with
  | App (f, [ tbl; k; _ ])
    when nl_name f = Some "Hashtbl.replace" && mentions_req_text ~decl_of:ctx.decl_of k.ty
         && not (names_request_keyed_global ctx tbl) ->
      ctx.fire ~default_on:true ~node:k "request-keyed-table" (fun () ->
          Diag.make ~code:"lint/request-keyed-table" ~span:k.loc ~path:k.path
            ~fixes:[ hint "use Bounded.Cache, or gate the key with Req.one-of?" ]
            "a table keyed by request data grows with the client's requests; use Bounded.Cache or gate the key with Req.one-of?")
  | _ -> ()

(* a generic store's [Hashtbl.replace] sees only its type variable, so a
   module-level table whose declared key type holds request data fires at the val too (through
   growing_container's traversal: mutex, atomic, ref, tuples, aliases, record fields) *)
let request_keyed_global ctx (root : expr) =
  if (not ctx.in_test) && ctx.carrier.ckind = "val" && request_keyed_ty ~decl_of:ctx.decl_of root.ty then
        ctx.fire ~default_on:true ~node:root "request-keyed-table" (fun () ->
            Diag.make ~code:"lint/request-keyed-table" ~span:root.loc ~path:root.path
              ~fixes:[ hint "use Bounded.Cache, or gate the key with Req.one-of?" ]
              "a module-level table keyed by request data grows with the client's requests; use Bounded.Cache or gate the key with Req.one-of?")

(* ---------- lock order and split critical sections ---------- *)

let is_lock_call (e : expr) = match e.e with App (h, _ :: _ :: _) -> Lock_walk.is_lock h | _ -> false
let allows_lint (c : carrier) lint = List.exists (fun (_, al) -> List.mem_assoc lint al) c.callows
let node_id (e : expr) = (e.path, e.loc.start.off, e.loc.stop.off)

(* lint/nested-lock: a lock call among the reachable expressions of a lock body whose call is in this
   root (any mutex: no lock order is declared), reported once per inner call at its span. Through a
   same-file named function the inner call lies in the helper: a (lint-allow ..) on the fn or val
   holding the outer section or on the one holding the inner call suppresses it, and the hint names
   the outer one. Conservative: a lambda the body only defines and never calls is reachable too.
   With lock levels, a (section, inner call) pair is silent when both levels are
   declared and strictly increase, or when they do not and the call is on the section's direct path
   (send/lock-order reports it). Each pair is decided at its own section's visit: a silent pair
   neither reports nor marks [nested_seen], so the call warns iff any pair warns, and the hint
   names the fn of the section whose pair warns. A declared, non-increasing pair off the direct
   path gets its own message (a closure the section defines). *)
let nested_lock ctx (root : expr) =
  let l = Lazy.force ctx.locks in
  let mem x xs = let id = node_id x in List.exists (fun y -> node_id y = id) xs in
  (* [None]: silent; [Some None]: a level unknown; [Some (Some (li, lo))]: declared, not increasing,
     off the direct path *)
  let pair (b : Lock_walk.body) (x : expr) =
    match (l.level b.mutex, x.e) with
    | Some lo, App (_, m :: _) -> (
        match l.level m with
        | Some li when li > lo || mem x b.run -> None
        | Some li -> Some (Some (li, lo))
        | None -> Some None)
    | _ -> Some None
  in
  let name (c : carrier) = String.concat "." c.cname in
  Infer.iter_expr
    (fun (c : expr) ->
      if is_lock_call c then
        List.iter
          (fun (b : Lock_walk.body) ->
            if b.call == c then
              List.iter
                (fun (x : expr) ->
                  let id = node_id x in
                  match if is_lock_call x && (not (Hashtbl.mem l.nested_seen id)) && not (ctx.is_template x) then pair b x else None with
                  | None -> ()
                  | Some declared ->
                    let inner = Hashtbl.find_opt l.holder id in
                    let also = match inner with Some c when c.cname <> ctx.carrier.cname -> c.callows | _ -> [] in
                    (* an allow on the outer section's carrier alone does not hide the call from
                       another root's section; one on the holder of the call does *)
                    if (not (allows_lint ctx.carrier "nested-lock")) || Option.fold ~none:false ~some:(fun c -> allows_lint c "nested-lock") inner then
                      Hashtbl.replace l.nested_seen id ();
                    let where =
                      match (ctx.carrier.cname, inner) with
                      | [], Some c when c.cname <> [] -> " on the function holding this call"
                      | [], _ -> ""
                      | _, Some c when c.cname <> ctx.carrier.cname -> Printf.sprintf " on `%s` or on the function holding this call" (name ctx.carrier)
                      | _ -> Printf.sprintf " on `%s`" (name ctx.carrier)
                    in
                    (* both levels declared: the fix is the inner level, not declaring levels *)
                    let first =
                      match declared with
                      | Some _ -> "raise the inner level"
                      | None -> "give both locks levels (`Mutex.new ~level:1 …` outside, `~level:2 …` inside)"
                    in
                    let fix =
                      if where = "" then first ^ ", or take one lock" else first ^ ", take one lock, or (lint-allow nested-lock \"order\")" ^ where
                    in
                    let msg =
                      match declared with
                      | Some (li, lo) ->
                          Printf.sprintf
                            "a lock body defines a closure taking level %d inside level %d; run in the section it deadlocks — raise the inner level, or (lint-allow nested-lock \"order\")"
                            li lo
                      | None ->
                          "a lock body takes another lock; nested locks have no declared order — give both locks levels, take one lock, or (lint-allow nested-lock \"order\")"
                    in
                    ctx.fire ~also ~default_on:true ~node:x "nested-lock" (fun () ->
                        Diag.make ~code:"lint/nested-lock" ~span:x.loc ~path:x.path ~fixes:[ hint fix ] msg))
                b.exprs)
          l.bodies)
    root

(* lint/split-critical-section, over one root (so sections in two functions are a known miss). A
   scoped walk: [ids] the local binders in scope (spelling -> binder id, so a shadowing binder is a
   different variable and a different mutex), [held] the binders holding a section's result on a
   mutex (binder id, mutex key), [guards] the mutex keys of sections an enclosing match or if
   branches on. Known misses: an alias of the mutex under another name ((let ((m2 m)) ..)) is a
   different key; a section reached through a helper function belongs to the helper's root. A
   binder is held when its initialiser (a let, let? or parallel bind, or the scrutinee of the match
   whose pattern binds it) is a lock call, contains one outside a lambda, or mentions a held binder
   (so a value derived from the read carries it). A second section on the same key
   fires when a held binder occurs free in its function or other arguments, or when it lies in a
   branch of a match/if whose scrutinee/condition is, holds or mentions such a section (in a [do],
   only its final expression gives its value). A cache fill (a ttl sweep or read under the lock,
   then non-sendable I/O that must stay outside it, then the store) fires by design: when a
   duplicate fill on a race is acceptable, the hint's allow is the answer (10 §4). *)
type split_scope = { ids : (string * int) list; held : (int * string) list; guards : string list }

let split_critical_section ctx (root : expr) =
  let counter = ref 0 in
  let bind st names keys =
    List.fold_left
      (fun st n ->
        incr counter;
        let id = !counter in
        { st with ids = (n, id) :: st.ids; held = List.map (fun k -> (id, k)) keys @ st.held })
      st names
  in
  let guard st keys = { st with guards = keys @ st.guards } in
  (* [f st e] at every node, parents first, descending where it answers true *)
  let rec walk f st (e : expr) =
    if f st e then begin
      let go = walk f st in
      match e.e with
      | Lit _ | Var _ | Todo _ | Unreachable | Omit -> ()
      | Ctor { args; _ } | List args | Tuple args | Do args -> List.iter go args
      | App (x, xs) -> go x; List.iter go xs
      | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
      | Update (x, fs, _) -> go x; List.iter (fun (_, y) -> go y) fs
      | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) | Assert (x, _) | Assume x | Unsafe (x, _) -> go x
      | RuntimeCheck (_, p, k) -> go p; go k
      | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
      | Lambda (ps, b) -> walk f (bind st (List.map fst ps) []) b
      | Let (bs, b) ->
          walk f (List.fold_left (fun st (p, x) -> walk f st x; bind st (Lock_walk.pat_vars p) (keys st x)) st bs) b
      | LetQ { binds; body; _ } ->
          walk f (List.fold_left (fun st (p, x, _) -> walk f st x; bind st (Lock_walk.pat_vars p) (keys st x)) st binds) body
      | Letrec (fs, b) ->
          let st = bind st (List.map (fun (n, _, _, _) -> n) fs) [] in
          List.iter (fun (_, ps, _, x) -> walk f (bind st (List.map fst ps) []) x) fs;
          walk f st b
      | If (c, a, b) ->
          go c;
          let st' = guard st (keys st c) in
          walk f st' a; walk f st' b
      | Match (s, cls) ->
          go s;
          let ks = keys st s in
          List.iter
            (fun (c : clause) ->
              let st = bind (guard st ks) (Lock_walk.pat_vars c.pat) ks in
              Option.iter (walk f st) c.guard;
              walk f st c.body)
            cls
      | Parallel { pool; binds; body } ->
          go pool;
          List.iter (fun (_, x) -> go x) binds;
          walk f (List.fold_left (fun st' (n, x) -> bind st' [ n ] (keys st x)) st binds) body
    end
  (* a mutex expression's key: a local by its binder where the walk bound it *)
  and key st (e : expr) =
    let e = unwrap e in
    match e.e with
    | Var { ml; def = None; nli = None; _ } -> (
        match List.assoc_opt ml st.ids with Some i -> Some (Printf.sprintf "local:%s#%d" ml i) | None -> Lock_walk.mutex_key e)
    | Field (x, fl, _, _) -> Option.map (fun k -> k ^ "." ^ fl) (key st x)
    | _ -> Lock_walk.mutex_key e
  (* the keys of the held binders [e] mentions free *)
  and mentions st (e : expr) =
    let acc = ref [] in
    walk
      (fun st' (x : expr) ->
        (match x.e with
        | Var { ml; def = None; nli = None; _ } -> (
            match List.assoc_opt ml st'.ids with
            | Some id -> List.iter (fun (i, k) -> if i = id then acc := k :: !acc) st'.held
            | None -> ())
        | _ -> ());
        true)
      st e;
    !acc
  (* the keys [e]'s value comes from: the sections it holds outside a lambda, and the held binders it mentions *)
  (* only the final expression of a [do] gives its value: a section in an earlier position is discarded *)
  and keys st (e : expr) =
    let acc = ref [] in
    walk
      (fun st' (x : expr) ->
        match x.e with
        | Lambda _ -> acc := mentions st' x @ !acc; false
        | Do xs -> (match List.rev xs with last :: _ -> acc := keys st' last @ !acc | [] -> ()); false
        | App (_, m :: _ :: _) when is_lock_call x -> Option.iter (fun k -> acc := k :: !acc) (key st' m); true
        | Var _ -> acc := mentions st' x @ !acc; true
        | _ -> true)
      st e;
    List.sort_uniq compare !acc
  in
  walk
    (fun st (e : expr) ->
      (match e.e with
      | App (_, m :: fn :: rest) when is_lock_call e -> (
          match key st m with
          | Some k when List.mem k st.guards || List.exists (fun a -> List.mem k (mentions st a)) (fn :: rest) ->
              if ctx.once "split-critical-section" e then
                ctx.fire ~default_on:true ~node:e "split-critical-section" (fun () ->
                    Diag.make ~code:"lint/split-critical-section" ~span:e.loc ~path:e.path
                      ~fixes:
                        [ hint
                            "read and write in one Mutex.swap_lock body, or Eio.Flight.get when the second section stores what an I/O call computed; if the work between the sections must run \
                             outside the lock, (lint-allow split-critical-section \"why\")" ]
                      "the read in the first lock section decides the write in the second; concurrent callers \
                       interleave between them — do both in one Mutex.swap_lock")
          | _ -> ())
      | _ -> ());
      true)
    { ids = []; held = []; guards = [] } root

(* lint/flight-reentrant: the compute lambda of an Eio.Flight.get (resolved, Mode.prelude_qname) whose
   body, not under a nested lambda, calls Eio.Flight.get on the same flight binder (Lock_walk.mutex_key).
   The lint sees the flight, not the key; a named compute and a nested lambda are not followed. Reported
   once per inner call, at it. *)
let flight_get (e : expr) =
  match e.e with
  | App (h, flight :: _ :: _ :: compute :: _) when Mode.prelude_qname h = Some [ "Eio"; "Flight"; "get" ] -> Some (flight, compute)
  | _ -> None

let flight_reentrant ctx (root : expr) =
  Infer.iter_expr
    (fun (outer : expr) ->
      match flight_get outer with
      | Some (flight, { e = Lambda (_, body); _ }) -> (
          match Lock_walk.mutex_key flight with
          | None -> ()
          | Some k ->
              let rec go (x : expr) =
                (match flight_get x with
                | Some (f2, _) when Lock_walk.mutex_key f2 = Some k && ctx.once "flight-reentrant" x ->
                    ctx.fire ~default_on:true ~node:x "flight-reentrant" (fun () ->
                        Diag.make ~code:"lint/flight-reentrant" ~span:x.loc ~path:x.path
                          ~fixes:
                            [ hint
                                (if ctx.carrier.cname = [] then "(lint-allow flight-reentrant \"reason\")"
                                 else Printf.sprintf "(lint-allow flight-reentrant \"reason\") on `%s`" (String.concat "." ctx.carrier.cname)) ]
                          "the compute function calls Flight.get on the same flight; for the same key the leader waits for itself — compute the inner value first, or use another flight")
                | _ -> ());
                match x.e with Lambda _ -> () | _ -> List.iter go (Total.children x)
              in
              go body)
      | _ -> ())
    root

(* lint/quota-per-call: an argument passed under the label [quota] that is itself a
   Quota.make call (resolved, Mode.prelude_qname). The typed tree drops labels, so the label is read
   off the callee's arrow type, parameter by parameter against the canonical-order arguments. A quota
   made at the call site bounds one call; it belongs in main or a module-level let. Paid or not: the
   lint is syntactic on the label and the resolved constructor. Reported once per argument. *)
let quota_per_call_report ctx (a : expr) =
  ctx.fire ~default_on:true ~node:a "quota-per-call" (fun () ->
      Diag.make ~code:"lint/quota-per-call" ~span:a.loc ~path:a.path
        ~fixes:
          [ hint
              (if ctx.carrier.cname = [] then "(lint-allow quota-per-call \"reason\")"
               else Printf.sprintf "(lint-allow quota-per-call \"reason\") on `%s`" (String.concat "." ctx.carrier.cname)) ]
        "a quota made at the call site bounds one call; make it once (in main or a module-level let) and pass it")

(* [Https.with-quota o q n] whose [q] is a direct Quota.make call: the argument, or None *)
let https_quota_arg (e : expr) =
  match e.e with
  | App (h, _ :: (q : expr) :: _) when (match (sql_unwrap h).e with Var { nli = Some { ml_name = "Nl_rt_https.with_quota"; _ }; _ } -> true | _ -> false) -> (
      match q.e with App (m, _) when Mode.prelude_qname m = Some [ "Quota"; "make" ] -> Some q | _ -> None)
  | _ -> None

let quota_per_call ctx (e : expr) =
  match e.e with
  | App (h, args) ->
      let rec go (ty : Ty.t) args =
        match (Ty.repr ty, args) with
        | Ty.TArrow (l, _, r), (a : expr) :: rest ->
            (match (l, a.e) with
            | Ty.Labelled "quota", App (m, _) when Mode.prelude_qname m = Some [ "Quota"; "make" ] && ctx.once "quota-per-call" a ->
                quota_per_call_report ctx a
            | _ -> ());
            go r rest
        | _ -> ()
      in
      go h.ty args;
      (* the Https branch: in a fn body every node is inside the fn; elsewhere only inside a lambda (below) *)
      if ctx.carrier.ckind = "fn" then
        Option.iter (fun q -> if ctx.once "quota-per-call" q then quota_per_call_report ctx q) (https_quota_arg e)
  | Lambda (_, body) ->
      (* the module-level (val o (Https.with-quota (Https.origin ..) (Quota.make ~limit:N) 1)) is the idiom and does
         not fire; the same call inside a lambda runs once per call of it *)
      Infer.iter_expr
        (fun x -> Option.iter (fun q -> if ctx.once "quota-per-call" q then quota_per_call_report ctx q) (https_quota_arg x))
        body
  | _ -> ()

(* --- lint/connect-in-test and lint/deploy-fallback: default on and not suppressible (neither is in
   [decl_lints] nor [expr_lints], so (lint-allow ..) cannot name them); [analyse] reports them
   directly. --- *)

(* the shims that open a database connection or build its config from the environment *)
let connect_targets =
  [ "Nl_rt_eio.deploy_select"; "Nl_rt_sql.connect"; "Nl_rt_sql.connect_read_only"; "Nl_rt_sql.pool"; "Nl_rt_sql.pool_read_only";
    (* the lazy pools connect on their first take *)
    "Nl_rt_sql.pool_lazy"; "Nl_rt_sql.pool_read_only_lazy";
    "Nl_rt_mssql.connect"; "Nl_rt_mssql.connect_read_only"; "Nl_rt_mssql.pool"; "Nl_rt_mssql.pool_read_only";
    "Nl_rt_sql.config_of"; "Nl_rt_mssql.config_of";
    (* the pure entry points behind them, which a user .nli shim could call with ~under_test:false *)
    "Nl_rt.Deploy.select_with"; "Nl_rt_sql.config_of_with"; "Nl_rt_mssql.config_of_with";
    (* the MSSQL connect and pool over a caller's transport, reachable only through a user .nli shim *)
    "Nl_rt_mssql.connect_via"; "Nl_rt_mssql.pool_via";
    (* the real HTTPS client only (Https.send through Https.Test.client is the test double) *)
    "Nl_rt_https.client_env";
    (* the two that read the real trust store (client-of-net and Test.install do not) *)
    "Nl_rt_https.install_env"; "Nl_rt_https.trust_env" ]

let connect_in_test_message = "a test-io reaches a real connection; tests run against fakes and pure parts — connect in main"
let deploy_fallback_message = "the fallback for a failed environment selection is production; fail instead"

(* the OCaml name an imported val is checked as (Env.nli_checked_ml_name): a dotless shim under its import's
   path; [ml_name] stays as it is (Emit.var_text qualifies it) *)
let checked_ml_name (file : file) (vi : Env.value_info) =
  match vi.origin with
  | `Import _ when not (String.contains vi.ml_name '.') ->
      List.find_map
        (fun (i : import) ->
          let modpath = String.split_on_char '.' i.imodule in
          List.find_map
            (function
              | Nli.NVal { name; attrs; _ } ->
                  let pre, n = Env.split_dotted name in
                  if modpath @ pre @ [ n ] = vi.vpath then Some (Env.nli_checked_ml_name ~modpath name attrs) else None
              | Nli.NType _ -> None)
            i.iitems)
        file.imports
      |> Option.value ~default:vi.ml_name
  | _ -> vi.ml_name

(* [body] (a test-io's) names one of [connect_targets], itself or through same-file top-level fns it applies
   or references, up to 3 fns deep; a fn is entered again only with more depth left than before *)
let reaches_connect ctx (body : expr) =
  let fns = Lazy.force ctx.memo.top_fns in
  let entered = Hashtbl.create 8 in
  let rec reaches depth (e : expr) =
    let found = ref false in
    Infer.iter_expr
      (fun (x : expr) ->
        if not !found then
          match x.e with
          | Var { nli = Some vi; _ } when List.mem (checked_ml_name ctx.file vi) connect_targets -> found := true
          | Var { def = Some d; nli = None; _ } when depth > 0 && Option.value (Hashtbl.find_opt entered d) ~default:(-1) < depth - 1 -> (
              Hashtbl.replace entered d (depth - 1);
              match top_lookup ctx fns d with Some b -> if reaches (depth - 1) b then found := true | None -> ())
          | _ -> ())
      e;
    !found
  in
  reaches 3 body

let is_shim name (h : expr) = match (sql_unwrap h).e with Var { nli = Some { ml_name; _ }; _ } -> ml_name = name | _ -> false

(* the expression a local or same-file top-level val [v] is bound to, by the scope at [v] *)
let bound_to ctx (v : expr) = match scope_of ctx v v with Body (b, _) | Top_val (b, _) -> Some b | Opaque_local | Nonlocal -> None

(* a [(result Deploy.selected _)]: the only scrutinee or [Result] argument the fallback lint looks at *)
let selection_typed (e : expr) =
  match Ty.repr e.ty with
  | Ty.TCon ({ modpath = []; name = "result" }, a :: _) -> (
      match Ty.repr a with Ty.TCon ({ modpath = [ "Deploy" ]; name = "selected" }, []) -> true | _ -> false)
  | _ -> false

(* [e] is an application of [Deploy.select], directly or through a bound name, up to [depth] hops *)
let rec is_select ctx depth (e : expr) =
  let e = sql_unwrap e in
  match e.e with
  | App (h, _) -> is_shim "Nl_rt_eio.deploy_select" h
  | Var { nli = None; _ } when depth > 0 -> ( match bound_to ctx e with Some b -> is_select ctx (depth - 1) b | None -> false)
  | _ -> false

let ctor_name ml = match String.rindex_opt ml '.' with Some i -> String.sub ml (i + 1) (String.length ml - i - 1) | None -> ml

(* [e] yields production: through let, if, match and do tails (and an [Ok] wrapper), a [Deploy.Prod]
   construction, an application of [Deploy.prod-settings], or a name bound to one, up to [depth] hops *)
let rec yields_prod ctx depth (e : expr) =
  let e = sql_unwrap e in
  let go = yields_prod ctx depth in
  match e.e with
  | Ctor { ml; args = [ _ ]; _ } when ctor_name ml = "Prod" -> (
      match Ty.repr e.ty with Ty.TCon ({ modpath = [ "Deploy" ]; name = "selected" }, []) -> true | _ -> false)
  | Ctor { ml = "Ok"; args = [ x ]; _ } -> go x
  | App (h, _) -> is_shim "Nl_rt.Deploy.prod_settings" h
  | Var { nli = None; _ } when depth > 0 -> ( match bound_to ctx e with Some b -> yields_prod ctx (depth - 1) b | None -> false)
  | Let (_, b) | LetQ { body = b; _ } | Letrec (_, b) | RuntimeCheck (_, _, b) -> go b
  | If (_, a, b) -> go a || go b
  | Match (_, cs) -> List.exists (fun (c : clause) -> go c.body) cs
  | Do es -> ( match List.rev es with l :: _ -> go l | [] -> false)
  | _ -> false

(* [e]'s type is [(Deploy.settings Deploy.prod)] *)
let prod_settings_typed (e : expr) =
  match Ty.repr e.ty with
  | Ty.TCon ({ modpath = [ "Deploy" ]; name = "settings" }, [ a ]) -> (
      match Ty.repr a with Ty.TCon ({ modpath = [ "Deploy" ]; name = "prod" }, []) -> true | _ -> false)
  | _ -> false

let selected_typed (e : expr) =
  match Ty.repr e.ty with Ty.TCon ({ modpath = [ "Deploy" ]; name = "selected" }, []) -> true | _ -> false

let prod_readers = [ "Nl_rt.Deploy.host"; "Nl_rt.Deploy.port"; "Nl_rt.Deploy.database"; "Nl_rt.Deploy.user"; "Nl_rt.Deploy.password_env" ]

(* [e] uses production somewhere, not only in its tail. Some sub-expression is a [Deploy.Prod]
   construction, a call typed [(Deploy.settings Deploy.prod)] ([prod-settings], or a fn returning one), or a name of
   that type (or [Deploy.selected]) bound to one of these, up to [depth] hops. [Deploy.no-prod] is not production, and
   the arguments of the five readers are skipped (the production host in a log line). A name with no visible binding
   (a parameter) is not followed. *)
let rec contains_prod ctx depth (e : expr) =
  let e = sql_unwrap e in
  let go = contains_prod ctx depth in
  match e.e with
  | App (h, _) when List.exists (fun r -> is_shim r h) prod_readers -> false
  | Ctor { ml; args = [ _ ]; _ } when ctor_name ml = "Prod" && selected_typed e -> true
  | App (_, _) when prod_settings_typed e -> true
  | Var { nli = None; _ } when depth > 0 && (prod_settings_typed e || selected_typed e) -> (
      match bound_to ctx e with Some b -> contains_prod ctx (depth - 1) b | None -> false)
  | _ -> List.exists go (Total.children e)

(* a fallback body is production: it yields production (its tail) or uses it anywhere *)
let fallback_prod ctx (e : expr) = yields_prod ctx 3 e || contains_prod ctx 3 e

(* an arm a failed selection can take: an [Error] pattern, or a catch-all *)
let rec error_arm = function
  | PCtor (c, _, _, _, _) -> ctor_name c = "Error"
  | PWild | PVar _ -> true
  | PAs (p, _) -> error_arm p
  | POr ps -> List.exists error_arm ps
  | PLit _ | PList _ | PCons _ | PTuple _ | PRecord _ -> false

(* [h] names one of [names] (a prelude val with no shim attribute carries its OCaml name, [Result.is_error]) *)
let is_prelude_val names (h : expr) = match (sql_unwrap h).e with Var { nli = Some { ml_name; _ }; _ } -> List.mem ml_name names | _ -> false

(* [c] is [(Result.is_error sel)] ([`Error]) or [(Result.is_ok sel)] ([`Ok]) over a selection *)
let selection_test ctx (c : expr) =
  match (sql_unwrap c).e with
  | App (h, [ r ]) when selection_typed r && is_select ctx 3 r ->
      if is_prelude_val [ "Result.is_error" ] h then Some `Error
      else if is_prelude_val [ "Result.is_ok" ] h then Some `Ok
      else None
  | _ -> None

(* the node [e] is a production fallback for a failed [Deploy.select] (by use, not only by
   tail): a match on the selection whose error arm uses production; [Result.value] whose default does;
   [Result.fold] whose error lambda does; [(if (Result.is_error sel) a b)] whose [a] (for [is_ok], [b]) does;
   [(Option.value (Result.to_option sel) d)] whose [d] does *)
let deploy_fallback ctx (e : expr) =
  match e.e with
  | Match (s, cs) when selection_typed s ->
      is_select ctx 3 s && List.exists (fun (c : clause) -> error_arm c.pat && fallback_prod ctx c.body) cs
  | App (h, [ r; d ]) when selection_typed r && is_shim "Nl_rt.Result.value" h -> is_select ctx 3 r && fallback_prod ctx d
  | App (h, [ _; f; r ]) when selection_typed r && is_shim "Nl_rt.Result.fold" h -> (
      is_select ctx 3 r && match (sql_unwrap f).e with Lambda (_, b) -> fallback_prod ctx b | _ -> false)
  | If (c, a, b) -> (
      match selection_test ctx c with Some `Error -> fallback_prod ctx a | Some `Ok -> fallback_prod ctx b | None -> false)
  | App (h, [ o; d ]) when is_shim "Nl_rt.Option.value" h -> (
      match (sql_unwrap o).e with
      | App (h', [ r ]) when selection_typed r && is_prelude_val [ "Result.to_option" ] h' ->
          is_select ctx 3 r && fallback_prod ctx d
      | _ -> false)
  | _ -> false

(* --- lint/env-name-literal: Eio.Stdenv.getenv?'s name (argument 2) is a string literal at the call; a
   computed name, or a bare reference to the val (its name is then computed wherever it is applied), is
   reported. The literal names Deploy owns (NL_DEPLOY, NL_TEST_CHILD: Deploy.select and the test mark)
   are reported too. Its own pass, the shape of Https_check.check_file; default on and not
   suppressible --- *)
let getenv_ml = "Nl_rt_eio.getenv_opt"
let env_name_literal_message = "the name of Eio.Stdenv.getenv? must be a string literal at the call"
let deploy_env_names = [ "NL_DEPLOY"; "NL_TEST_CHILD" ]
let env_name_deploy_message name =
  Printf.sprintf "`%s` is read by Deploy (Deploy.select and the test mark), not Eio.Stdenv.getenv?" name

(* the nodes of [root] that break the rule, each with its message: the name argument of an application, or the bare
   reference *)
let env_name_sites (root : expr) =
  let acc = ref [] and heads = ref [] in
  Infer.iter_expr
    (fun (e : expr) ->
      match e.e with
      | App (h, args) when is_shim getenv_ml h -> (
          heads := sql_unwrap h :: !heads;
          match args with
          | [ _; name ] -> (
              match (sql_unwrap name).e with
              | Lit (Ast.LString s) when List.mem s deploy_env_names -> acc := (name, env_name_deploy_message s) :: !acc
              | Lit (Ast.LString _) -> ()
              | _ -> acc := (name, env_name_literal_message) :: !acc)
          | _ -> acc := (e, env_name_literal_message) :: !acc)
      | Var _ when is_shim getenv_ml e && not (List.memq e !heads) -> acc := (e, env_name_literal_message) :: !acc
      | _ -> ())
    root;
  List.rev !acc

(* lint/consume-once over one root (walker in Consume_lint): the walker gets the
   same-file fns by path and reports through [fire], with the consumed type's own allows; a contract
   (requires/ensures) root is a specification term and is skipped *)
let consume_once ctx (root : expr) =
  if Consume_lint.tracks ctx.file then
    let sigs = Lazy.force ctx.memo.top_sigs in
    if not (List.exists (fun (_, (fn : fn)) -> List.exists (fun (_, c) -> c == root) fn.contracts) sigs) then
      Consume_lint.check ctx.file ~carrier:ctx.carrier.cname ~sig_of:(top_lookup ctx sigs)
        ~report:(fun ~also ~node mk ->
          (* [fire] drops a template node; say so, so the walker does not count it *)
          (not (ctx.is_template node)) && (ctx.fire ~also ~default_on:true ~node "consume-once" mk; true))
        root

(* the declaration lints [analyse] fires by name (type heads, record fields, fn parameters, vals and
   sig vals, decoded records) and its per-root lints (unbounded-global-table, nested-lock,
   split-critical-section, flight-reentrant, consume-once); with [expr_lints] they are the suppressible names of
   [Expand.lint_names], which the test "lint_expr: lint_names are the declaration and expression lints" ties
   to these two lists *)
let decl_lints = [ "bool-pair"; "unrefined-int"; "phantom-alias"; "float-money"; "unused-field"; "float-time"; "unbounded-global-table";
    "nested-lock"; "split-critical-section"; "flight-reentrant"; "consume-once" ]

let expr_lints : (string * (ctx -> expr -> unit)) list =
  [ ("shell-argv", shell_argv); ("secret-literal", secret_literal); ("default-on-parse-failure", default_on_parse_failure);
    ("catch-discarded-at-init", catch_discarded_at_init); ("silent-drop", silent_drop); ("vacuous-guard", vacuous_guard);
    ("quota-per-call", quota_per_call); ("variant-eq", variant_eq); ("float-eq", float_eq); ("epsilon-compare", epsilon_compare);
    ("wildcard-sum-arm", wildcard_sum_arm); ("sentinel-zero", sentinel_zero); ("float-clock", float_clock);
    ("sql-like-param", sql_like_param); ("sql-write-reads", sql_write_reads); ("sql-blind-write", sql_blind_write); ("sql-status-write", sql_status_write); ("ui-wildcard-action", ui_wildcard_action);
    ("unkeyed-response", unkeyed_response); ("unkeyed-write", unkeyed_write); ("duration-compare", duration_compare); ("ui-impure-update", ui_impure_update); ("ui-update-root", ui_update_root);
    ("unbounded-read", unbounded_read); ("request-keyed-table", request_keyed_table) ]

(* Every lint the file would get, whether or not it is suppressed, and the (lint-allow ..) attributes
   that suppressed one, keyed (carrier path, lint name). The expression lints run only on a file
   that typed ([typed]). *)
let analyse ?(site = fun _ -> None) ?(call_span = fun _ -> None) ?(typed = true) (f : file) : (bool * Diag.t) list * int =
  let out = ref [] and in_type = ref false and used = Hashtbl.create 8 in
  let add d = out := (!in_type, d) :: !out in
  (* [fire allows lint mk]: report [mk ()] unless an allow of [lint] among [allows] (carrier path,
     attributes) suppresses it, in which case each such allow counts as used *)
  let fire allows lint mk =
    match List.filter (fun (_, al) -> List.mem_assoc lint al) allows with
    | [] -> add (mk ())
    | carriers -> List.iter (fun (p, _) -> Hashtbl.replace used (p, lint) ()) carriers
  in
  let rec type_decls tops =
    List.concat_map (function TType ds -> ds | TModule { body; _ } | TFunctor { body; _ } -> type_decls body | _ -> []) tops
  in
  let aliases =
    List.filter_map
      (fun (d : Ast.tydecl) -> match d.tdef with Alias t when d.tparams = [] -> Some (d.tname.name, t) | _ -> None)
      (type_decls f.tops)
  in
  let find kind q = List.filter (fun d -> d.lkind = kind && d.lname = q) f.lint_decls in
  let bools tys = List.filter (fun (_, t) -> is_bool aliases 0 t) tys in
  let types (d : Ast.tydecl) =
    in_type := true;
    let span = d.tname.loc and path = d.tname.ipath in
    let allows = [ (path, d.tallow) ] in
    match d.tdef with
    | Record fs ->
        let bs = List.filter (fun (fl : Ast.field) -> is_bool aliases 0 fl.fty) fs in
        let ballows = allows @ List.map (fun (fl : Ast.field) -> (fl.fname.ipath, field_allows fl)) bs in
        if List.length bs >= 2 then
          fire ballows "bool-pair" (fun () ->
              bool_pair ~span ~path ~who:d.tname.name ~what:"fields" (List.map (fun (fl : Ast.field) -> fl.fname.name) bs));
        let mixed = List.exists (fun (fl : Ast.field) -> has_refine aliases 0 fl.fty) fs in
        List.iter
          (fun (fl : Ast.field) ->
            let timed = time_prim aliases fl.fname.name fl.fty in
            Option.iter
              (fun prim ->
                fire ((fl.fname.ipath, field_allows fl) :: allows) "float-time" (fun () ->
                    float_time ~span:fl.fname.loc ~path:fl.fname.ipath ~shape:("field of " ^ d.tname.name) ~prim fl.fname.name))
              timed;
            (* where float-time fires, unrefined-int is skipped for the name *)
            if timed = None && is_bare_int aliases 0 fl.fty && (mixed || name_matches fl.fname.name) then
              fire ((fl.fname.ipath, field_allows fl) :: allows) "unrefined-int" (fun () ->
                  unrefined ~span:fl.fname.loc ~path:fl.fname.ipath ~shape:("field of " ^ d.tname.name) fl.fname.name);
            if is_bare_float aliases 0 fl.fty && money_name_matches fl.fname.name then
              fire ((fl.fname.ipath, field_allows fl) :: allows) "float-money" (fun () ->
                  float_money ~span:fl.fname.loc ~path:fl.fname.ipath ~shape:("field of " ^ d.tname.name) fl.fname.name))
          fs
    | Variant (cs, _) ->
        (* a payload is unnamed, so only bool-pair applies; it fires once per declaration, at the type's
           name, naming the first offending constructor (and the others) *)
        let pairs = List.filter (fun (_, tys) -> List.length (List.filter (is_bool aliases 0) tys) >= 2) cs in
        (match pairs with
         | (c, tys) :: rest ->
             let bs = List.mapi (fun i _ -> "#" ^ string_of_int (i + 1)) (List.filter (is_bool aliases 0) tys) in
             fire allows "bool-pair" (fun () -> bool_pair ~more:(List.map fst rest) ~span ~path ~who:c ~what:"payload positions" bs)
         | [] -> ())
    | Alias body ->
        (* a parameter the body never mentions makes (t a) and (t b) one type *)
        let used = Nli.ty_names body in
        List.iter
          (fun p ->
            if not (List.mem p used) then
              fire allows "phantom-alias" (fun () ->
                  Diag.make ~code:"lint/phantom-alias" ~span ~path
                    ~fixes:
                      [ { Diag.title = "make `" ^ d.tname.name ^ "` abstract in a sig"; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] } ]
                    (Printf.sprintf
                       "`%s` is unused in an alias, so `(%s a)` and `(%s b)` are the same type; make `%s` abstract in a `sig` to keep the index"
                       p d.tname.name d.tname.name d.tname.name)))
          d.tparams
    | Gadt _ -> ()
  in
  let fn_like ~span ~path ~(ds : lint_decl list) ~who (params : (string * Ast.ty) list) =
    let allows = List.map (fun d -> (d.lpath, d.lallow)) ds in
    let bs = bools params in
    if List.length bs >= 2 then fire allows "bool-pair" (fun () -> bool_pair ~span ~path ~who ~what:"parameters" (List.map fst bs));
    List.iter
      (fun (n, t) ->
        let timed = time_prim aliases n t in
        Option.iter (fun prim -> fire allows "float-time" (fun () -> float_time ~span ~path ~shape:("parameter of " ^ who) ~prim n)) timed;
        if timed = None && is_bare_int aliases 0 t && name_matches n then
          fire allows "unrefined-int" (fun () -> unrefined ~span ~path ~shape:("parameter of " ^ who) n);
        if is_bare_float aliases 0 t && money_name_matches n then
          fire allows "float-money" (fun () -> float_money ~span ~path ~shape:("parameter of " ^ who) n))
      params
  in
  let sig_vals mp ~body_fns items =
    in_type := false;
    List.iter
      (function
        | SigVal (n, _, { wty = TArrow (args, _); wsite; _ }) when not (List.mem n body_fns) -> (
            let ds = find "sigval" (mp @ [ n ]) in
            let span, path = match ds with d :: _ -> (d.lloc, d.lpath) | [] -> wsite in
            if path <> [] then
              let params = List.mapi (fun i (nm, t) -> (Option.value (Ast.arg_name nm) ~default:("#" ^ string_of_int (i + 1)), t)) args in
              fn_like ~span ~path ~ds ~who:n params)
        | _ -> ())
      items
  in
  let fns_of tops = List.concat_map (function TFn fs -> List.map (fun (fn : fn) -> fn.name) fs | _ -> []) tops in
  let rec walk mp tops =
    List.iter
      (function
        | TType ds -> List.iter types ds
        | TFn fs ->
            List.iter
              (fun (fn : fn) ->
                in_type := false;
                let ds = find "fn" (mp @ [ fn.name ]) @ find "sigval" (mp @ [ fn.name ]) in
                match ds with
                | d :: _ when List.length fn.rparams = List.length fn.params ->
                    fn_like ~span:d.lloc ~path:d.lpath ~ds ~who:fn.name
                      (List.map2 (fun (n, _) t -> (local_name n, t)) fn.params fn.rparams)
                | _ -> ())
              fs
        | TModule { name; sg; body; _ } | TFunctor { name; sg; body; _ } ->
            let mp' = mp @ [ name ] in
            Option.iter (sig_vals mp' ~body_fns:(fns_of body)) sg;
            walk mp' body
        | _ -> ())
      tops
  in
  Option.iter (sig_vals [] ~body_fns:(fns_of f.tops)) f.file_sig;
  walk [] f.tops;
  (* a request-library .nli val returning plain string (not suppressible) *)
  in_type := true;
  List.iter
    (fun (i : import) ->
      let head = List.hd (String.split_on_char '.' i.imodule) in
      if List.mem head request_modules then
        List.iter
          (function
            | Nli.NVal { name; ty; span; path; _ } ->
                let rec strip (t : Ast.ty) = match t with TRefine (_, b, _) | TSendable b -> strip b | t -> t in
                let rec final t = match strip t with Ast.TArrow (_, r) -> final r | t -> t in
                (* through the file's own types too (a record holding a string) *)
                let leaf = Nli.string_like in
                let reaches = fst (Nli.leaf_types ~leaf i.iitems) in
                let json m n = m = [ "Yojson"; "Safe" ] && (n = "t" || n = "view") in
                let jreaches = fst (Nli.leaf_types ~leaf:json i.iitems) in
                if Nli.ty_exists ~leaf ~via:(fun n -> List.mem n reaches) (final ty) then
                  let want = if Nli.ty_exists ~leaf:json ~via:(fun n -> List.mem n jreaches) (final ty) then "Req.json" else "Req.text" in
                  add
                    (Diag.make ~code:"lint/unmarked-request" ~span ~path
                       ~fixes:
                         [ { Diag.title = "declare the result " ^ want; applicability = Hint; kind = Some "rewrite_hint"; cls = Local; edits = [] } ]
                       (Printf.sprintf "`%s.%s` returns request-derived text as `string`; declare it `%s`" i.imodule name want))
            | _ -> ())
          i.iitems)
    f.imports;
  (* a user .nli val bound to a host-clock read without (effect ambient);
     reported at the item and not suppressible (the fix is the attribute) *)
  List.iter
    (fun (i : import) ->
      List.iter
        (function
          | Nli.NVal { name; attrs; span; path; _ } when not (List.mem Nli.Effect_ambient attrs) ->
              let target = nli_target i.imodule name attrs in
              if is_ambient_clock target then
                add
                  (Diag.make ~code:"lint/ambient-clock" ~span ~path
                     ~fixes:[ hint "mark it, or take an `Eio.clock` and call `Eio.Clock.now`" ]
                     (ambient_message name target))
          | _ -> ())
        i.iitems)
    f.imports;
  if typed then begin
    let reads = Hashtbl.create 32 in
    let decl_of = decl_of f and is_template = is_template ~site ~call_span in
    let locks =
      lazy
        (let holder = Hashtbl.create 8 in
         List.iter
           (fun (c, root, _) ->
             Infer.iter_expr (fun e -> if is_lock_call e && not (Hashtbl.mem holder (node_id e)) then Hashtbl.add holder (node_id e) c) root)
           (roots ~site f);
         { bodies = Lock_walk.bodies f; level = Lock_walk.levels f; holder; nested_seen = Hashtbl.create 8 })
    in
    let memo =
      let top_vals = lazy (top_table f (function TVal { name; body; _ } -> [ (name, body) ] | _ -> [])) in
      { top_vals;
        top_fns = lazy (top_table f (function TFn fs -> List.map (fun (fn : fn) -> (fn.name, fn.body)) fs | _ -> []));
        top_sigs = lazy (top_table f (function TFn fs -> List.map (fun (fn : fn) -> (fn.name, fn)) fs | _ -> []));
        dur_vals = lazy (List.filter (fun (_, b) -> uses_dur_conv b) (Lazy.force top_vals)) }
    in
    (* the test-io bodies, module bodies included: the roots of lint/connect-in-test (a plain (test ..) has no Eio.env) *)
    let test_ios =
      let rec go acc tops =
        List.fold_left (fun acc t -> match t with TTestIo (_, b) -> b :: acc | TModule { body; _ } | TFunctor { body; _ } -> go acc body | _ -> acc) acc tops
      in
      go [] f.tops
    in
    List.iter
      (fun (carrier, root, in_test) ->
        (* a node by (lint, path, span): copies an expansion makes of one source node count once *)
        let seen = Hashtbl.create 16 in
        let once lint (e : expr) =
          let k = (lint, e.path, e.loc.start.off, e.loc.stop.off) in
          if Hashtbl.mem seen k then false else (Hashtbl.add seen k (); true)
        in
        (* [in_type] is the declaration walk's shared flag: the expression pass runs last, so setting
           it per report cannot leak into a declaration lint. The template test is made only on
           the node a lint reports about (cheap: [site] is a lookup per call, but every node is many) *)
        let fire_at ?(also = []) ~default_on ~node lint mk =
          if not (is_template node) then begin
            in_type := default_on;
            fire (carrier.callows @ also) lint mk
          end
        in
        let ctx = { file = f; carrier; in_test; decl_of; is_template; once; fire = fire_at; locks; memo;
                    uses_dur_conv = lazy (root_uses_dur_conv f (Lazy.force memo.dur_vals) root) } in
        unbounded_global_table ctx root;
        request_keyed_global ctx root;
        nested_lock ctx root;
        split_critical_section ctx root;
        flight_reentrant ctx root;
        consume_once ctx root;
        (* not suppressible, so reported past [fire] and its carrier's allows *)
        let unsuppressible ~node code msg =
          if not (is_template node) && once code node then begin
            in_type := true;
            add (Diag.make ~code ~span:node.loc ~path:node.path msg)
          end
        in
        if List.memq root test_ios && reaches_connect ctx root then unsuppressible ~node:root "lint/connect-in-test" connect_in_test_message;
        List.iter (fun (node, msg) -> unsuppressible ~node "lint/env-name-literal" msg) (env_name_sites root);
        Infer.iter_expr
          (fun e ->
            node_fields reads e;
            List.iter (fun (_, l) -> l ctx e) expr_lints;
            if deploy_fallback ctx e then unsuppressible ~node:e "lint/deploy-fallback" deploy_fallback_message)
          root)
      (roots ~site f);
    (* lint/unused-field: a record declared in the file with a decoding deriver, a field of which no
       root reads (by name: a same-named field of another type counts, so this errs quiet) *)
    in_type := false;
    List.iter
      (fun (d : Ast.tydecl) ->
        match d.tdef with
        | Record fs when List.exists (fun x -> List.mem x [ "yojson"; "sexp"; "of-req-json" ]) d.derive ->
            List.iter
              (fun (fl : Ast.field) ->
                if not (Hashtbl.mem reads fl.fname.name) then
                  fire [ (d.tname.ipath, d.tallow) ] "unused-field" (fun () ->
                      Diag.make ~code:"lint/unused-field" ~span:fl.fname.loc ~path:fl.fname.ipath
                        ~fixes:[ hint "read the field, or drop it from the type" ]
                        (Printf.sprintf "field `%s` of `%s` is decoded but never read" fl.fname.name d.tname.name)))
              fs
        | _ -> ())
      (type_decls f.tops)
  end;
  if typed then begin
    in_type := true;
    let fields (d : Ast.tydecl) = match d.tdef with Record fs -> fs | Variant (_, inl) -> List.concat_map snd inl | Alias _ | Gadt _ -> [] in
    let sites =
      List.concat_map (fun d -> List.map (fun (n, _) -> (d.lpath, n, d.lloc)) d.lallow) f.lint_decls
      @ List.concat_map
          (fun d -> List.concat_map (fun (fl : Ast.field) -> List.map (fun (n, _) -> (fl.fname.ipath, n, fl.fname.loc)) (field_allows fl)) (fields d))
          (type_decls f.tops)
    in
    let reported = Hashtbl.create 8 in
    List.iter
      (fun (p, n, span) ->
        if not (Hashtbl.mem used (p, n) || Hashtbl.mem reported (p, n)) then begin
          Hashtbl.replace reported (p, n) ();
          add
            (Diag.make ~code:"lint/unused-allow" ~span ~path:p ~fixes:[ hint (Printf.sprintf "remove (lint-allow %s ..)" n) ]
               (Printf.sprintf "lint-allow %s suppresses nothing here: remove it" n))
        end)
      sites
  end;
  (* a (lint-allow ..) of a (query ..) is copied onto each principal case's literal; it counts once *)
  let counted = Hashtbl.create 8 in
  Hashtbl.iter (fun (p, n) () -> Hashtbl.replace counted (match site p with Some ("sql-queries", qp) -> (`Query qp, n) | _ -> (`Path p, n)) ()) used;
  (List.rev !out, Hashtbl.length counted)

(* The driver lints a file twice: [run] while typing, [allow_count] for the trust summary. One
   analysis serves both: the last one, keyed by the file (physical identity) and [typed] (an
   immutable pair swapped in one write, so a reader in another domain sees a whole entry). The key
   holds only the file and [typed]: it assumes every caller on one file passes the same [site] and
   [call_span] (the driver does), a different one is served the cached result. *)
let last : (file * bool * ((bool * Diag.t) list * int)) option ref = ref None

let analysed ?site ?call_span ?(typed = true) f =
  match !last with
  | Some (g, t, r) when g == f && t = typed -> r
  | _ ->
      let r = analyse ?site ?call_span ~typed f in
      last := Some (f, typed, r);
      r

(* type declarations and the default-on expression lints always; fn params, vals and sig vals only
   under --strict *)
let run ~strict ?site ?call_span ?typed f =
  List.filter_map (fun (is_type, d) -> if strict || is_type then Some d else None) (fst (analysed ?site ?call_span ?typed f))
let allow_count ?site ?call_span f = snd (analysed ?site ?call_span f)
