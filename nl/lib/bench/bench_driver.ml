(* Model drivers. A driver is one function from a call to a reply; [recording] and [replay] make a
   real run reproducible. Nothing here prints. *)

type tokens = { input : int; cache_creation : int; cache_read : int; output : int; cost_usd : float option }
type call = { task : string; model : string; lang : Bench_task.lang; iter : int; system : string; prompt : string }
type reply = { text : string; tokens : tokens option; duration_ms : int option }
type t = { name : string; run : call -> (reply, string) result }

let total t = t.input + t.cache_creation + t.cache_read + t.output

(* ---- claude ---- *)

let claude_argv ~model ~system ~prompt =
  [ "-p"; prompt; "--model"; model; "--output-format"; "json"; "--max-turns"; "1"; "--tools"; ""; "--system-prompt";
    system; "--strict-mcp-config"; "--setting-sources"; "project"; "--no-session-persistence" ]

type failure = Transient of string | Permanent of string

let snippet s =
  let s = String.map (function '\n' | '\r' -> ' ' | c -> c) (String.trim s) in
  if String.length s <= 200 then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back 200) ^ "…"

(* The CLI can print warnings (to stderr, merged into [out] by Bench_proc.run) before and after its
   one JSON result line: only the first line that starts with '{' is parsed. *)
let result_line out =
  List.find_opt
    (fun l ->
      let t = String.trim l in
      t <> "" && t.[0] = '{')
    (String.split_on_char '\n' out)

let parse_claude ~model ~exit out =
  let field k j = match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null in
  let int_of k j = match field k j with `Int n -> n | _ -> 0 in
  if exit = 124 || exit = 137 then Error (Transient (Printf.sprintf "claude: timed out (exit %d)" exit))
  else if exit = 126 || exit = 127 then Error (Permanent (Printf.sprintf "claude: cannot run (exit %d): %s" exit (snippet out)))
  else
    match Yojson.Safe.from_string (Option.value (result_line out) ~default:"") with
    | exception Yojson.Json_error _ -> Error (Transient (Printf.sprintf "claude: unparseable output (exit %d): %s" exit (snippet out)))
    | `Assoc _ as j -> (
        let subtype = match field "subtype" j with `String s -> s | _ -> "" in
        match field "api_error_status" j with
        | `Int n when n = 429 || n >= 500 -> Error (Transient (Printf.sprintf "claude: api error %d" n))
        | `Int n -> Error (Permanent (Printf.sprintf "claude: api error %d" n))
        | _ when subtype = "error_during_execution" -> Error (Transient "claude: error_during_execution")
        | _ when subtype <> "success" -> Error (Permanent ("claude: subtype " ^ subtype))
        | _ when field "type" j <> `String "result" -> Error (Permanent "claude: output is not a result object")
        | _ when field "is_error" j <> `Bool false -> Error (Permanent "claude: is_error")
        | _ when exit <> 0 -> Error (Permanent (Printf.sprintf "claude: exit %d" exit))
        | _ -> (
            match field "result" j with
            | `String text -> (
                let keys = match field "modelUsage" j with `Assoc l -> List.map fst l | _ -> [] in
                if not (List.mem model keys) then Error (Permanent ("model mismatch: " ^ String.concat ", " keys))
                else
                  let u = field "usage" j in
                  let cost_usd = match field "total_cost_usd" j with `Float f -> Some f | `Int n -> Some (float_of_int n) | _ -> None in
                  Ok
                    {
                      text;
                      tokens =
                        Some
                          {
                            input = int_of "input_tokens" u;
                            cache_creation = int_of "cache_creation_input_tokens" u;
                            cache_read = int_of "cache_read_input_tokens" u;
                            output = int_of "output_tokens" u;
                            cost_usd;
                          };
                      duration_ms = None;
                    })
            | _ -> Error (Permanent "claude: result is not a string")))
    | _ -> Error (Transient (Printf.sprintf "claude: unparseable output (exit %d): %s" exit (snippet out)))

let rec rm_rf p =
  match Unix.lstat p with
  | exception Unix.Unix_error _ -> ()
  | { st_kind = Unix.S_DIR; _ } ->
      Array.iter (fun n -> rm_rf (Filename.concat p n)) (try Sys.readdir p with Sys_error _ -> [||]);
      (try Unix.rmdir p with Unix.Unix_error _ -> ())
  | _ -> ( try Unix.unlink p with Unix.Unix_error _ -> ())

let retry_delays = [ 10.; 30.; 90. ]

(* [envs]: a model listed there runs with that whole environment, and its tokens carry no cost (the CLI
   prices every provider at Anthropic rates, so over another base URL its total_cost_usd is meaningless). *)
let claude ?(exe = "claude") ?(sleep = Unix.sleepf) ?(envs = []) ~timeout_s () =
  let once (c : call) =
    let env = List.assoc_opt c.model envs in
    (* a spawn that fails (a temp dir, a pipe, create_process) is this cell's driver error, not the run's *)
    match
      let cwd = Filename.temp_dir "nl-bench-claude" "" in
      let t0 = Unix.gettimeofday () in
      let exit, out =
        Fun.protect ~finally:(fun () -> rm_rf cwd) (fun () ->
            Bench_proc.run ?env ~cwd ~timeout_s exe (claude_argv ~model:c.model ~system:c.system ~prompt:c.prompt))
      in
      (exit, out, int_of_float ((Unix.gettimeofday () -. t0) *. 1000.))
    with
    | exception Unix.Unix_error (e, fn, _) -> Error (Permanent (Printf.sprintf "claude: %s: %s" fn (Unix.error_message e)))
    | exception Sys_error m -> Error (Permanent ("claude: " ^ m))
    | exit, out, ms ->
        Result.map
          (fun r ->
            let tokens = if env = None then r.tokens else Option.map (fun t -> { t with cost_usd = None }) r.tokens in
            { r with tokens; duration_ms = Some ms })
          (parse_claude ~model:c.model ~exit out)
  in
  let run (c : call) =
    if String.length c.system + String.length c.prompt > Bench_prompt.max_prompt then Error "prompt exceeds 96 KiB"
    else if String.contains c.prompt '\000' || String.contains c.system '\000' then Error "prompt contains NUL"
    else
      let rec go delays =
        match once c with
        | Ok r -> Ok r
        | Error (Permanent m) -> Error m
        | Error (Transient m) -> (
            match delays with
            | [] -> Error (m ^ " (after 4 attempts)")
            | d :: rest ->
                sleep d;
                go rest)
      in
      go retry_delays
  in
  { name = "claude"; run }

let probe d ~model =
  d.run
    { task = "probe"; model; lang = Bench_task.Nl; iter = 1; system = Bench_prompt.base_system;
      prompt = "reply with the single word pong" }

(* ---- recording and replay ---- *)

let rec mkdir_p d =
  if not (Sys.file_exists d) then (
    mkdir_p (Filename.dirname d);
    try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let cell_dir dir (c : call) = List.fold_left Filename.concat dir [ c.task; c.model; Bench_task.lang_name c.lang ]
let iter_file dir c suffix = Filename.concat (cell_dir dir c) (Printf.sprintf "iter-%d.%s" c.iter suffix)
let write_file path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)
let read_file path = In_channel.with_open_bin path In_channel.input_all
let remove path = if Sys.file_exists path then Sys.remove path

let tokens_json t =
  Yojson.Safe.to_string
    (`Assoc
       [
         ("input", `Int t.input);
         ("cache_creation", `Int t.cache_creation);
         ("cache_read", `Int t.cache_read);
         ("output", `Int t.output);
         ("cost_usd", match t.cost_usd with Some f -> `Float f | None -> `Null);
       ])
  ^ "\n"

let tokens_of_json s =
  let j = Yojson.Safe.from_string s in
  let f k = match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null in
  let i k = match f k with `Int n -> n | _ -> 0 in
  {
    input = i "input";
    cache_creation = i "cache_creation";
    cache_read = i "cache_read";
    output = i "output";
    cost_usd = (match f "cost_usd" with `Float x -> Some x | `Int n -> Some (float_of_int n) | _ -> None);
  }

let recording ~dir d =
  let run c =
    let r = d.run c in
    mkdir_p (cell_dir dir c);
    let p = iter_file dir c in
    (match r with
    | Ok r -> (
        remove (p "error");
        write_file (p "reply") r.text;
        match r.tokens with Some t -> write_file (p "usage.json") (tokens_json t) | None -> remove (p "usage.json"))
    | Error m ->
        remove (p "reply");
        remove (p "usage.json");
        write_file (p "error") m);
    r
  in
  { name = d.name; run }

(* [~rel] (Bench.run passes --deterministic): the error texts name the file relative to [dir]. *)
let replay ?(rel = false) ~dir () =
  let run c =
    let p = iter_file dir c in
    let shown = if rel then iter_file "" c else p in
    if Sys.file_exists (p "error") then Error (read_file (p "error"))
    else if not (Sys.file_exists (p "reply")) then Error ("replay: no " ^ shown "reply")
    else
      match if Sys.file_exists (p "usage.json") then Some (tokens_of_json (read_file (p "usage.json"))) else None with
      | exception _ -> Error ("replay: bad " ^ shown "usage.json")
      | tokens -> Ok { text = read_file (p "reply"); tokens; duration_ms = None }
  in
  { name = "replay"; run }

(* ---- null and ref ---- *)

let fence_tag = function Bench_task.Nl -> "nl" | Bench_task.Ocaml -> "ocaml"

let null =
  let run (c : call) =
    let text =
      match c.lang with
      | Bench_task.Nl -> "```nl\n(val bench-null : int 0)\n```"
      | Bench_task.Ocaml -> "```ocaml\nlet bench_null : int = 0\n```"
    in
    Ok { text; tokens = None; duration_ms = None }
  in
  { name = "null"; run }

let ref_ ~tasks_dir =
  let run (c : call) =
    let path = Filename.concat (Filename.concat tasks_dir c.task) ("ref." ^ Bench_task.ext c.lang) in
    match read_file path with
    | exception Sys_error _ -> Error ("ref: no " ^ path)
    | src -> Ok { text = "```" ^ fence_tag c.lang ^ "\n" ^ Bench_prompt.nl_end src ^ "```"; tokens = None; duration_ms = None }
  in
  { name = "ref"; run }
