let z3_version = Cache.z3_version
let options = Cache.options
let default_rlimit = 5_000_000
let sentinel = "%%nl-done"

type model_entry =
  | Const of { name : string; sort : string; value : string }
  | Fn of { name : string; sort : string; cases : (string list * string) list; default : string }

type model = model_entry list
type verdict = Unsat | Sat of model | Timeout | Unknown of string

type proc = { pid : int; wfd : Unix.file_descr; rfd : Unix.file_descr; buf : Buffer.t }

type t = { mutable proc : proc option; mutable ver : string; mutable n : int; exe : string }

(* ---- s-expressions ---- *)

type sx = A of string | L of sx list

let tokenize s =
  let n = String.length s in
  let toks = ref [] in
  let i = ref 0 in
  while !i < n do
    (match s.[!i] with
     | ' ' | '\n' | '\t' | '\r' -> incr i
     | ';' -> while !i < n && s.[!i] <> '\n' do incr i done
     | '(' -> toks := `Open :: !toks; incr i
     | ')' -> toks := `Close :: !toks; incr i
     | '|' ->
       let j = try String.index_from s (!i + 1) '|' with Not_found -> n - 1 in
       toks := `Atom (String.sub s (!i + 1) (j - !i - 1)) :: !toks;
       i := j + 1
     | '"' ->
       let j = try String.index_from s (!i + 1) '"' with Not_found -> n - 1 in
       toks := `Atom (String.sub s !i (j - !i + 1)) :: !toks;
       i := j + 1
     | _ ->
       let j = ref !i in
       while !j < n && not (String.contains " \n\t\r()|;\"" s.[!j]) do incr j done;
       toks := `Atom (String.sub s !i (!j - !i)) :: !toks;
       i := !j);
  done;
  List.rev !toks

let parse_sexps s =
  let rec item = function
    | `Atom a :: rest -> Some (A a, rest)
    | `Open :: rest ->
      let rec go acc = function
        | `Close :: rest -> (L (List.rev acc), rest)
        | [] -> (L (List.rev acc), [])
        | toks -> (match item toks with Some (x, r) -> go (x :: acc) r | None -> (L (List.rev acc), []))
      in
      Some (go [] rest)
    | _ -> None
  in
  let rec all acc toks =
    match toks with
    | [] -> List.rev acc
    | `Close :: rest -> all acc rest
    | _ -> (match item toks with Some (x, r) -> all (x :: acc) r | None -> List.rev acc)
  in
  all [] (tokenize s)

let rec render = function
  | A s ->
    (* Z3 names uninterpreted-sort values S!val!k *)
    let marker = "!val!" in
    let m = String.length marker in
    let rec find i = if i < 0 then None else if i + m <= String.length s && String.sub s i m = marker then Some i else find (i - 1) in
    (match find (String.length s - m) with
     | Some i -> Printf.sprintf "<%s#%s>" (String.sub s 0 i) (String.sub s (i + m) (String.length s - i - m))
     | None -> s)
  | L [ A "-"; x ] -> "-" ^ render x
  | L [ A "/"; a; b ] -> render a ^ "/" ^ render b
  | L l -> "(" ^ String.concat " " (List.map render l) ^ ")"

let rec conj_eqs = function
  | L [ A "="; a; b ] -> Some [ (a, b) ]
  | L (A "and" :: cs) ->
    List.fold_left (fun acc c -> match (acc, conj_eqs c) with Some a, Some b -> Some (a @ b) | _ -> None) (Some []) cs
  | _ -> None

let parse_cases params body =
  let names = List.map fst params in
  let case_of cond =
    match conj_eqs cond with
    | None -> None
    | Some eqs ->
      let pick p =
        List.find_map
          (fun (a, b) -> match (a, b) with A x, v when x = p -> Some (render v) | v, A x when x = p -> Some (render v) | _ -> None)
          eqs
      in
      let vs = List.map pick names in
      if List.for_all Option.is_some vs && List.length eqs = List.length names then Some (List.map Option.get vs) else None
  in
  let rec go acc = function
    | L [ A "ite"; cond; v; rest ] as whole ->
      (match case_of cond with Some args -> go ((args, render v) :: acc) rest | None -> (List.rev acc, render whole))
    | other -> (List.rev acc, render other)
  in
  go [] body

let parse_model text =
  let entry = function
    | L [ A "define-fun"; A name; L []; sort; v ] -> Some (Const { name; sort = render sort; value = render v })
    | L [ A "define-fun"; A name; L ps; sort; body ] ->
      let params = List.filter_map (function L [ A p; s ] -> Some (p, render s) | _ -> None) ps in
      let cases, default = parse_cases params body in
      Some (Fn { name; sort = render sort; cases; default })
    | _ -> None
  in
  match parse_sexps text with
  | [ L items ] -> List.filter_map entry items
  | other -> List.filter_map entry other

(* ---- process ---- *)

let find_exe () =
  let path = Option.value (Sys.getenv_opt "PATH") ~default:"" in
  List.find_map
    (fun d ->
      if d = "" then None
      else
        let f = Filename.concat d "z3" in
        if Sys.file_exists f && not (Sys.is_directory f) then (try Unix.access f [ Unix.X_OK ]; Some f with _ -> None) else None)
    (String.split_on_char ':' path)

let memory_mb = 2048

let spawn exe =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
  (* z3 memory capped (MB); an obligation over it is an error answer or a dead solver, Unknown *)
  let pid = Unix.create_process exe [| exe; "-in"; "-smt2"; Printf.sprintf "-memory:%d" memory_mb |] in_r out_w null in
  Unix.close in_r; Unix.close out_w; Unix.close null;
  { pid; wfd = in_w; rfd = out_r; buf = Buffer.create 4096 }

let kill_proc p =
  (try Unix.kill p.pid Sys.sigkill with _ -> ());
  (try Unix.close p.wfd with _ -> ());
  (try Unix.close p.rfd with _ -> ());
  (try ignore (Unix.waitpid [] p.pid) with _ -> ())

let stop t =
  match t.proc with
  | None -> ()
  | Some p ->
    t.proc <- None;
    (try ignore (Unix.write_substring p.wfd "(exit)\n" 0 7) with _ -> ());
    kill_proc p

exception Dead
exception Wall

let write_all p s =
  let n = String.length s in
  let rec go o = if o < n then go (o + Unix.write_substring p.wfd s o (n - o)) in
  try go 0 with Unix.Unix_error _ -> raise Dead

(* Send [cmds], then read output lines until the sentinel echo; the lines before it. *)
let exchange p ~deadline cmds =
  write_all p (cmds ^ "\n(echo \"" ^ sentinel ^ "\")\n");
  let chunk = Bytes.create 65536 in
  let lines = ref [] in
  let rec next_line () =
    let s = Buffer.contents p.buf in
    match String.index_opt s '\n' with
    | Some i ->
      Buffer.clear p.buf;
      Buffer.add_substring p.buf s (i + 1) (String.length s - i - 1);
      String.sub s 0 i
    | None ->
      let left = deadline -. Unix.gettimeofday () in
      if left <= 0. then raise Wall;
      (match Unix.select [ p.rfd ] [] [] left with
       | [], _, _ -> raise Wall
       | _ ->
         let k = try Unix.read p.rfd chunk 0 (Bytes.length chunk) with Unix.Unix_error _ -> 0 in
         if k = 0 then raise Dead;
         Buffer.add_subbytes p.buf chunk 0 k;
         next_line ())
  in
  let rec loop () =
    let l = String.trim (next_line ()) in
    if l = "\"" ^ sentinel ^ "\"" || l = sentinel then () else (lines := l :: !lines; loop ())
  in
  loop ();
  List.rev !lines

let preamble rlimit =
  Printf.sprintf
    "(reset)\n(set-option :smt.random_seed 0)\n(set-option :sat.random_seed 0)\n(set-option :model true)\n(set-option :rlimit %d)\n(set-logic QF_UFLIA)\n"
    rlimit

let parse_version lines =
  match List.find_map (fun l -> match parse_sexps l with [ L [ A ":version"; A v ] ] -> Some v | _ -> None) lines with
  | Some v -> if String.length v >= 2 && v.[0] = '"' then String.sub v 1 (String.length v - 2) else v
  | None -> "unknown"

let boot t =
  let p = spawn t.exe in
  t.n <- t.n + 1;
  t.proc <- Some p;
  try t.ver <- parse_version (exchange p ~deadline:(Unix.gettimeofday () +. 10.) "(get-info :version)")
  with Dead | Wall -> t.proc <- None; kill_proc p; t.ver <- "unknown"; State.uncacheable := true

let start () =
  (try Sys.set_signal Sys.sigpipe Sys.Signal_ignore with _ -> ());
  match find_exe () with
  | None -> Error `Missing
  | Some exe ->
    let t = { proc = None; ver = "unknown"; n = 0; exe } in
    boot t;
    Ok t

let version t = t.ver

let detected =
  let v =
    lazy
      (match start () with
      | Error `Missing -> "missing"
      | Ok t -> Fun.protect ~finally:(fun () -> stop t) (fun () -> version t))
  in
  fun () -> Lazy.force v
let spawns t = t.n

(* ---- verdicts ---- *)

let is_resource_exhaustion r = r = "canceled" || r = "max. resource limit exceeded"

let reason_of lines =
  match List.find_map (fun l -> match parse_sexps l with [ L [ A ":reason-unknown"; A r ] ] -> Some r | _ -> None) lines with
  | Some r -> if String.length r >= 2 && r.[0] = '"' then String.sub r 1 (String.length r - 2) else r
  | None -> "unknown"

let error_text l =
  let p = "(error \"" in
  let n = String.length p in
  let l = if String.length l >= n && String.sub l 0 n = p then String.sub l n (String.length l - n) else l in
  if String.length l >= 2 && String.sub l (String.length l - 2) 2 = "\")" then String.sub l 0 (String.length l - 2) else l

let starts_with p l = String.length l >= String.length p && String.sub l 0 (String.length p) = p

(* An (error ...) line means a command was dropped, so a verdict beside it cannot be trusted. *)
let run p ~rlimit ~wall_s script =
  let deadline = Unix.gettimeofday () +. wall_s in
  let out = exchange p ~deadline (preamble rlimit ^ script) in
  match List.find_opt (starts_with "(error") out with
  | Some e -> (Unknown ("z3 error: " ^ error_text e), false)
  | None ->
    (match List.find_opt (fun l -> l = "sat" || l = "unsat" || l = "unknown") out with
     | Some "unsat" -> (Unsat, true)
     | Some "sat" -> (Sat (parse_model (String.concat "\n" (exchange p ~deadline "(get-model)"))), true)
     | Some _ ->
       let r = reason_of (exchange p ~deadline "(get-info :reason-unknown)") in
       ((if is_resource_exhaustion r then Timeout else Unknown r), true)
     | None -> (Unknown (match List.find_opt (fun l -> l <> "") out with Some l -> l | None -> "no verdict"), false))

let on_script : (string -> unit) ref = ref ignore

let uncached t ~rlimit ~wall_s script =
  !on_script script;
  if t.proc = None then boot t;
  match t.proc with
  | None -> State.uncacheable := true; (Unknown "z3 could not be started", false)
  | Some p ->
    (try run p ~rlimit ~wall_s script
     with
     | Wall -> stop t; (Timeout, false)
     | Dead -> stop t; (Unknown "z3 exited unexpectedly", false))

(* ---- cache encoding ---- *)

let model_to_json m =
  `List
    (List.map
       (function
         | Const { name; sort; value } ->
           `Assoc [ ("const", `String name); ("sort", `String sort); ("value", `String value) ]
         | Fn { name; sort; cases; default } ->
           `Assoc
             [ ("fn", `String name); ("sort", `String sort); ("default", `String default);
               ("cases", `List (List.map (fun (a, v) -> `List [ `List (List.map (fun s -> `String s) a); `String v ]) cases)) ])
       m)

let verdict_to_json = function
  | Unsat -> `Assoc [ ("verdict", `String "unsat") ]
  | Timeout -> `Assoc [ ("verdict", `String "timeout") ]
  | Unknown r -> `Assoc [ ("verdict", `String "unknown"); ("reason", `String r) ]
  | Sat m -> `Assoc [ ("verdict", `String "sat"); ("model", model_to_json m) ]

let verdict_of_json j =
  let open Yojson.Safe.Util in
  try
    match j |> member "verdict" |> to_string with
    | "unsat" -> Some Unsat
    | "timeout" -> Some Timeout
    | "unknown" -> Some (Unknown (j |> member "reason" |> to_string))
    | "sat" ->
      let entry e =
        match member "const" e with
        | `String name -> Const { name; sort = to_string (member "sort" e); value = to_string (member "value" e) }
        | _ ->
          let case c = match to_list c with [ a; v ] -> (List.map to_string (to_list a), to_string v) | _ -> failwith "case" in
          Fn { name = to_string (member "fn" e); sort = to_string (member "sort" e); default = to_string (member "default" e);
               cases = List.map case (to_list (member "cases" e)) }
      in
      Some (Sat (List.map entry (to_list (member "model" j))))
    | _ -> None
  with _ -> None

let count_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i acc = if i + m > n then acc else go (i + 1) (if String.sub s i m = sub then acc + 1 else acc) in
  go 0 0

let check t ?(cache = true) ?(rlimit = default_rlimit) ?(wall_s = 10.) ~script () =
  if count_sub script "(check-sat" > 1 then Unknown "script has more than one (check-sat)"
  else
    let key = Cache.key ~version:t.ver ~script ~rlimit in
    (* The key is α-canonical, so a hit may come from a script with other constant names: a model
       is stored under the canonical names ([%k], marked "canonical") and given back under this
       script's. A sat entry without the mark is re-solved. *)
    let names = Logic.canonical_names script in
    let rename pairs = function
      | Const c -> ( match List.assoc_opt c.name pairs with Some n -> Const { c with name = n } | None -> Const c)
      | f -> f
    in
    let to_canonical = List.concat_map (fun (raw, id, c) -> [ (raw, c); (id, c) ]) names in
    let of_canonical = List.map (fun (raw, _, c) -> (c, raw)) names in
    let stored j = match j with `Assoc kv -> List.mem_assoc "canonical" kv | _ -> false in
    let hit =
      if not cache then None
      else
        match Cache.lookup key with
        | Some j -> (
            match verdict_of_json j with Some (Sat m) when stored j -> Some (Sat (List.map (rename of_canonical) m)) | Some (Sat _) -> None | v -> v)
        | None -> None
    in
    match hit with
    | Some v -> v
    | None ->
      let v, cacheable = uncached t ~rlimit ~wall_s script in
      (* whatever the cache would decline to store, the request may not be memoised *)
      if not cacheable then State.uncacheable := true;
      (if cache && cacheable then
         match v with
         | Sat m -> (
             match verdict_to_json (Sat (List.map (rename to_canonical) m)) with
             | `Assoc kv -> Cache.store key (`Assoc (kv @ [ ("canonical", `Bool true) ]))
             | j -> Cache.store key j)
         | v -> Cache.store key (verdict_to_json v));
      v
