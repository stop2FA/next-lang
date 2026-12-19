(* Decoding a method's params object into a [Dispatch.req]. Each key is a long
   flag of the CLI command with [-] as [_]; [table] is checked against the real binary's --help. *)

type kind =
  | Flag | Int | Int_opt | Str_opt | Str | Strs | Num_opt | Files | File | Target | Target_name | Format | Deterministic | Runtime_checks

let b v = `Bool v
let n v = `Int v

(* (key, kind, default); a [Str] whose default is [`Null] is required *)
let maxd = ("max_diagnostics", Int, n 20)
let fmt = ("format", Format, `String "json")
let det = ("deterministic", Deterministic, b true)
let strict = ("strict", Flag, b false)
let tgt = ("target", Target_name, `String "ocaml")
let flag k = (k, Flag, b false)
let rc d = ("runtime_checks", Runtime_checks, b d)
let refine_keys = [ flag "no_refine"; flag "no_cache"; ("budget", Int_opt, `Null); flag "deny_assume"; flag "deny_unsafe" ]
let opt_str k = (k, Str_opt, `Null)

let table : (string * (string * kind * Yojson.Safe.t) list) list =
  [ ( "check",
      [ ("files", Files, `Null); fmt; maxd; flag "terse"; det; flag "deny_warnings"; flag "fmt_check"; strict; tgt; rc false ]
      @ refine_keys @ [ opt_str "apply" ] );
    ( "expand",
      [ ("file", File, `Null); fmt; det; maxd; opt_str "node"; ("depth", Int_opt, `Null); flag "raw"; flag "step"; flag "trace";
        flag "derive"; opt_str "sql_texts" ] );
    ( "emit",
      [ ("file", File, `Null); fmt; det; maxd; strict; tgt; rc false ] @ refine_keys
      @ [ opt_str "out"; flag "build"; opt_str "name"; flag "module"; opt_str "into"; flag "allow_runtime" ] );
    ( "build",
      [ opt_str "file"; fmt; det; maxd; strict; opt_str "target"; rc false ] @ refine_keys
      @ [ opt_str "serve_dir"; opt_str "check"; opt_str "project"; opt_str "name"; opt_str "mount"; opt_str "page";
          opt_str "assets"; flag "tracked"; flag "native"; opt_str "out" ] );
    ("type", [ ("file", File, `Null); ("node", Str, `Null); fmt; det; maxd; strict; tgt ]);
    ("sig", [ ("target", Target, `Null); fmt; det; maxd; strict ]);
    ("examples", [ fmt; det; maxd; strict; opt_str "topic"; ("root", Str, `String ".") ]);
    ("vocab", [ fmt; flag "core"; flag "json" ]);
    ("fmt", [ ("files", Files, `Null); fmt; det; flag "check" ]);
    ( "test",
      [ ("files", Files, `Null); fmt; det; maxd; strict; tgt; rc true ] @ refine_keys
      @ [ opt_str "name"; opt_str "filter"; ("cases", Int_opt, `Null); ("seed", Int_opt, `Null); ("timeout", Num_opt, `Null);
          opt_str "keep"; ("serve_dir", Strs, `List []); flag "no_serve_check" ] );
    ( "audit",
      [ ("files", Files, `Null); fmt; det; maxd; strict; tgt; flag "partial"; flag "parallel"; flag "refine"; flag "provenance"; flag "catch"; flag "sql"; flag "no_cache";
        ("budget", Int_opt, `Null) ] );
    ("scope", [ ("files", Files, `Null); fmt; det; maxd; tgt; opt_str "base" ]) ]

exception Bad of string

let type_name = function
  | Flag | Runtime_checks | Deterministic -> "a boolean"
  | Int -> "an integer"
  | Int_opt -> "an integer or null"
  | Str | File | Target -> "a string"
  | Str_opt -> "a string or null"
  | Num_opt -> "a number or null"
  | Strs -> "an array of strings"
  | Files -> "a non-empty array of strings"
  | Format -> "\"json\""
  | Target_name -> "\"ocaml\" or \"melange\""

(* a value checked against its kind; [Null] on an optional kind is absent *)
let check_value key kind (v : Yojson.Safe.t) : Yojson.Safe.t =
  let bad () =
    raise (Bad (Printf.sprintf "parameter %s must be %s" key (if kind = Deterministic then "true" else type_name kind)))
  in
  match (kind, v) with
  | (Flag | Runtime_checks), `Bool _ -> v
  | Deterministic, `Bool true -> v
  | Int, `Int _ -> v
  | Int_opt, (`Int _ | `Null) -> v
  | (Str | File | Target), `String _ -> v
  | Str_opt, (`String _ | `Null) -> v
  | Num_opt, `Int i -> `Float (float_of_int i)
  | Num_opt, (`Float _ | `Null) -> v
  | Files, `List (_ :: _ as l) when List.for_all (function `String _ -> true | _ -> false) l -> v
  | Strs, `List l when List.for_all (function `String _ -> true | _ -> false) l -> v
  | Format, `String "json" -> v
  | Target_name, `String ("ocaml" | "melange") -> v
  | _ -> bad ()

(* the one source of the shape messages, shared with [string_fields] *)
let fields_of (params : Yojson.Safe.t option) =
  match params with None -> [] | Some (`Assoc l) -> l | Some _ -> raise (Bad "params must be an object")

let unknown k meth = raise (Bad (Printf.sprintf "unknown parameter %s for %s" k meth))
let missing k = raise (Bad ("missing parameter " ^ k))

(* the params of a non-tool method ([open]/[change]/[close]/[shutdown]/[stats]): exactly [keys],
   each a required string, in [keys] order; the messages are [decode]'s *)
let string_fields meth keys (params : Yojson.Safe.t option) : (string list, string) result =
  try
    let given = fields_of params in
    List.iter (fun (k, _) -> if not (List.mem k keys) then unknown k meth) given;
    Ok
      (List.map
         (fun k ->
           match List.assoc_opt k given with
           | None -> missing k
           | Some v -> ( match check_value k Str v with `String s -> s | _ -> assert false))
         keys)
  with Bad m -> Error m

let decode meth (params : Yojson.Safe.t option) : (Dispatch.req, string) result =
  try
    let rows = match List.assoc_opt meth table with Some r -> r | None -> raise (Bad ("unknown method " ^ meth)) in
    let given = fields_of params in
    let has_rc = List.exists (fun (k, _, _) -> k = "runtime_checks") rows in
    List.iter
      (fun (k, _) ->
        if not (List.exists (fun (k', _, _) -> k' = k) rows || (has_rc && k = "no_runtime_checks")) then unknown k meth)
      given;
    if List.mem_assoc "runtime_checks" given && List.mem_assoc "no_runtime_checks" given then
      raise (Bad "runtime_checks and no_runtime_checks are exclusive");
    let no_rc =
      match List.assoc_opt "no_runtime_checks" given with
      | None | Some (`Bool false) -> None
      | Some (`Bool true) -> Some (`Bool false)
      | Some _ -> raise (Bad "parameter no_runtime_checks must be a boolean")
    in
    let vals =
      List.map
        (fun (k, kind, d) ->
          let v =
            match (k, List.assoc_opt k given) with
            | "runtime_checks", None -> Option.value no_rc ~default:d
            | _, Some `Null when List.mem kind [ Int_opt; Str_opt; Num_opt ] -> d
            | _, None -> (
                match kind with
                | Files | File | Target -> missing k
                | Str when d = `Null -> missing k
                | _ -> d)
            | _, Some v -> check_value k kind v
          in
          (k, v))
        rows
    in
    let has k = List.mem_assoc k vals in
    let get k = List.assoc k vals in
    let bool k = match get k with `Bool x -> x | _ -> false in
    let int k = match get k with `Int x -> x | _ -> 0 in
    let int_opt k = match get k with `Int x -> Some x | _ -> None in
    let str k = match get k with `String s -> s | _ -> "" in
    let str_opt k = match get k with `String s -> Some s | _ -> None in
    let files () = match get "files" with `List l -> List.map (function `String s -> s | _ -> "") l | _ -> [] in
    let flag_or k f o = if has k then f o else o in
    let opts =
      let o = { (Driver.default_opts ()) with format = Json; deterministic = true } in
      o
      |> flag_or "max_diagnostics" (fun o -> { o with Driver.max_diagnostics = int "max_diagnostics" })
      |> flag_or "terse" (fun o -> { o with Driver.terse = bool "terse" })
      |> flag_or "deny_warnings" (fun o -> { o with Driver.deny_warnings = bool "deny_warnings" })
      |> flag_or "fmt_check" (fun o -> { o with Driver.fmt_check = bool "fmt_check" })
      |> flag_or "strict" (fun o -> { o with Driver.strict = bool "strict" })
      |> flag_or "runtime_checks" (fun o -> { o with Driver.runtime_checks = bool "runtime_checks" })
      |> flag_or "no_refine" (fun o -> { o with Driver.refine = not (bool "no_refine") })
      |> flag_or "no_cache" (fun o -> { o with Driver.cache = not (bool "no_cache") })
      |> flag_or "budget" (fun o -> { o with Driver.budget = int_opt "budget" })
      |> flag_or "deny_assume" (fun o -> { o with Driver.deny_assume = bool "deny_assume" })
      |> flag_or "deny_unsafe" (fun o -> { o with Driver.deny_unsafe = bool "deny_unsafe" })
      |> flag_or "target" (fun o -> { o with Driver.target = Option.value (Target.of_string (str "target")) ~default:Target.Ocaml })
    in
    Ok
      (match meth with
      | "check" -> Dispatch.Check { opts; apply = str_opt "apply"; files = files () }
      | "expand" ->
          Expand { opts; node = str_opt "node"; depth = int_opt "depth"; raw = bool "raw"; step = bool "step";
                   trace = bool "trace"; derive = bool "derive"; sql_texts = str_opt "sql_texts"; file = str "file" }
      | "emit" ->
          Emit { opts; out = str_opt "out"; build = bool "build"; name = str_opt "name"; module_ = bool "module";
                 into = str_opt "into"; allow_runtime = bool "allow_runtime"; file = str "file" }
      | "build" ->
          let target =
            match str_opt "target" with
            | None -> None
            | Some t -> (
                match Target.of_string t with Some t -> Some t | None -> raise (Bad "parameter target must be \"ocaml\" or \"melange\""))
          in
          Build { opts; target; file = str_opt "file"; serve_dir = str_opt "serve_dir"; check = str_opt "check"; project = str_opt "project";
                  name = str_opt "name"; mount = str_opt "mount"; page = str_opt "page"; assets = str_opt "assets";
                  tracked = bool "tracked"; native = bool "native"; out = str_opt "out" }
      | "type" -> Type { opts; node = str "node"; file = str "file" }
      | "sig" -> Sig { opts; target = str "target" }
      | "examples" -> Examples { opts; topic = str_opt "topic"; root = str "root" }
      | "vocab" -> Vocab { format = Json; core = bool "core"; json = bool "json" }
      | "fmt" -> Fmt { opts; check = bool "check"; files = files () }
      | "test" ->
          Test { opts; name = str_opt "name"; filter = str_opt "filter"; cases = int_opt "cases"; seed = int_opt "seed";
                 timeout = (match get "timeout" with `Float f -> Some f | _ -> None); keep = str_opt "keep";
                 serve_dirs = (match get "serve_dir" with `List l -> List.map (function `String s -> s | _ -> "") l | _ -> []);
                 serve_check = not (bool "no_serve_check"); files = files () }
      | "scope" -> Scope { opts; base = str_opt "base"; files = files () }
      | _ ->
          Audit { opts; partial = bool "partial"; parallel = bool "parallel"; refine = bool "refine"; provenance = bool "provenance";
                  catch = bool "catch"; sql = bool "sql"; files = files () })
  with Bad m -> Error m
