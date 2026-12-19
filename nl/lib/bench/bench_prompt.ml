(* The prompt template and reply -> file extraction. *)

let max_prompt = 96 * 1024

let checker_cmd_of ~strict = function
  | Bench_task.Nl -> if strict then "nl check --strict --format text solution.nl" else "nl check --format text solution.nl"
  | Bench_task.Ocaml -> "ocamlfind ocamlopt -c solution.ml"

let checker_cmd (t : Bench_task.t) lang = checker_cmd_of ~strict:(Bench_task.invariants t) lang

let no_block k =
  Printf.sprintf "no code block: the reply must contain exactly one fenced code block (found %d)" k

(* Longest prefix of whole lines within [n] bytes, then the marker. *)
let cap n s =
  if String.length s <= n then s
  else
    let head = String.sub s 0 n in
    let keep = match String.rindex_opt head '\n' with Some i -> String.sub head 0 (i + 1) | None -> "" in
    keep ^ "… (truncated)"

let nl_end s = if s <> "" && s.[String.length s - 1] = '\n' then s else s ^ "\n"

let base_system = "You write complete source files. Answer with the file in one fenced code block."

let lang_label = function Bench_task.Nl -> "nl" | Bench_task.Ocaml -> "OCaml"

(* The one-page reference rides in the system prompt so the provider can cache it across calls. *)
let system_prompt lang ~page =
  base_system ^ "\n\n=== " ^ lang_label lang ^ " reference (one page) ===\n" ^ page ^ "=== end of reference ===\n"

let assemble ?(iteration = 2) ?(strict = false) lang ~task ~previous =
  let l, f, fence =
    match lang with
    | Bench_task.Nl -> ("nl", "solution.nl", "nl")
    | Bench_task.Ocaml -> ("OCaml", "solution.ml", "ocaml")
  in
  let b = Buffer.create 4096 in
  let add = Buffer.add_string b in
  add (Printf.sprintf "You are writing one %s source file, %s. The reference above is all the documentation you have.\n" l f);
  add "You cannot run anything; a harness checks your file and shows you the checker's output.\n\n";
  add "=== Task ===\n";
  add (nl_end task);
  add "=== end of task ===\n";
  (match previous with
  | None -> ()
  | Some (file, out) ->
      add (Printf.sprintf "\n=== Your previous %s (iteration %d) ===\n" f (iteration - 1));
      add (match file with Some s -> nl_end s | None -> "(your previous reply had no usable code block)\n");
      add "=== end of previous file ===\n\n";
      add (Printf.sprintf "=== Output of `%s` on it ===\n" (checker_cmd_of ~strict lang));
      add (nl_end (cap 8192 out));
      add "=== end of checker output ===\n");
  add (Printf.sprintf "Reply with the complete %s in exactly one fenced code block (```%s ... ```).\n" f fence);
  add "Give the whole file, not a diff or a fragment. You may add helper definitions.\n";
  Buffer.contents b

(* A fence line: at most 3 spaces, then a run of >= 3 backticks. Returns (run length, rest). *)
let fence_of line =
  let n = String.length line in
  let i = ref 0 in
  while !i < n && !i < 4 && line.[!i] = ' ' do incr i done;
  if !i > 3 then None
  else
    let j = ref !i in
    while !j < n && line.[!j] = '`' do incr j done;
    if !j - !i >= 3 then Some (!j - !i, String.sub line !j (n - !j)) else None

let normalise s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  String.iteri (fun i c -> if not (c = '\r' && i + 1 < n && s.[i + 1] = '\n') then Buffer.add_char b c) s;
  Buffer.contents b

let extract reply =
  let lines = String.split_on_char '\n' (normalise reply) in
  let unclosed = ref false in
  let rec outside blocks = function
    | [] -> List.rev blocks
    | l :: r -> ( match fence_of l with Some (k, _) -> inside blocks k [] r | None -> outside blocks r)
  and inside blocks k acc = function
    | [] -> unclosed := true; List.rev blocks
    | l :: r -> (
        match fence_of l with
        | Some (m, rest) when m >= k && String.trim rest = "" -> outside (List.rev acc :: blocks) r
        | _ -> inside blocks k (l :: acc) r)
  in
  match outside [] lines with
  | [ ls ] when not !unclosed ->
      let rec trim = function "" :: r -> trim r | l -> l in
      Ok (match trim (List.rev ls) with [] -> "\n" | r -> String.concat "\n" (List.rev r) ^ "\n")
  | bs -> Error (List.length bs)
