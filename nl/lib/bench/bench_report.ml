(* Pure reporting for nl bench-agent: cell, bar and summary JSON, text lines and the RESULTS
   document. No I/O: [results_md] returns the string. [score] and [median] live here because RESULTS
   needs them; Bench_stats re-exports them. *)

type bar = {
  model : string option;
  nl_median : float option;
  ocaml_median : float option;
  met : bool option;
  tasks : int;
}

type cell = {
  task : string;
  model : string;
  lang : Bench_task.lang;
  iterations_to_green : int option;
  tokens : int option;
  cache_read : int;  (* summed over iterations; 0 without tokens *)
  hidden_tests_pass : bool option;
  error : string option;
  codes : (string * int) list;
  tags : string list;
  no_block : int;
  faults : int;
  warnings : int;  (* warning diagnostics of the final iteration's checker run; 0 for OCaml *)
  contracts : Contracts.t;  (* contract coverage of the final iteration's file; zero for OCaml *)
}

type meta = {
  date : string;
  commit : string;
  driver : string;
  models : string list;
  langs : Bench_task.lang list;
  iterations : int;
  task_count : int;
  set_digest : string;
  nl_page_sha : string;
  ocaml_page_sha : string;
  command : string;
  isolation : string option;
  wall_s : float option;
  cost_usd : float option;
  base_urls : (string * string) list;  (* model, ANTHROPIC_BASE_URL of its --env-file *)
  cost_excluded : string list;  (* models run over an --env-file: their cost is not reported *)
  artefacts_note : string option;
  out : string;  (* --out as given on the command line *)
  record : string option;  (* --record as given *)
}

let score = function None -> 9 | Some n -> n

let median = function
  | [] -> None
  | l ->
      let a = Array.of_list (List.sort compare l) in
      let n = Array.length a in
      if n mod 2 = 1 then Some (float_of_int a.(n / 2)) else Some (float_of_int (a.((n / 2) - 1) + a.(n / 2)) /. 2.)

(* Σ(tokens − cache_read) + Σcache_read / 10 over the cells that have tokens (a cache read costs 0.1×). *)
let billed_equiv cs =
  List.fold_left
    (fun a c -> match c.tokens with Some t -> a +. float_of_int (t - c.cache_read) +. (float_of_int c.cache_read /. 10.) | None -> a)
    0. cs

(* ---- JSON ---- *)

let opt_int = function Some n -> `Int n | None -> `Null
let opt_bool = function Some b -> `Bool b | None -> `Null

let cell_json c : Yojson.Safe.t =
  `Assoc
    ([
       ("task", `String c.task);
       ("model", `String c.model);
       ("lang", `String (Bench_task.lang_name c.lang));
       ("iterations_to_green", opt_int c.iterations_to_green);
       ("tokens", opt_int c.tokens);
       ("hidden_tests_pass", opt_bool c.hidden_tests_pass);
     ]
    @ match c.error with Some e -> [ ("error", `String e) ] | None -> [])

let median_json : float option -> Yojson.Safe.t = function
  | None -> `Null
  | Some f -> if Float.is_integer f then `Int (int_of_float f) else `Float f

let bar_json (b : bar) : Yojson.Safe.t =
  `Assoc
    [
      ( "bar",
        `Assoc
          [
            ("model", match b.model with Some m -> `String m | None -> `Null);
            ("nl_median", median_json b.nl_median);
            ("ocaml_median", median_json b.ocaml_median);
            ("met", opt_bool b.met);
            ("tasks", `Int b.tasks);
          ] );
    ]

let summary_json ~cells ~errors ~results : Yojson.Safe.t =
  `Assoc
    [ ("summary", `Assoc [ ("cells", `Int cells); ("errors", `Int errors); ("results", `String results); ("ok", `Bool true) ]) ]

(* ---- text ---- *)

let med_text = function
  | None -> "-"
  | Some f -> if Float.is_integer f then string_of_int (int_of_float f) else Printf.sprintf "%g" f

let text_line ~cap c =
  let lang = Bench_task.lang_name c.lang in
  match c.error with
  | Some e -> Printf.sprintf "%s  %s  %-7serror: %s" c.task c.model lang e
  | None ->
      let it = match c.iterations_to_green with Some n -> Printf.sprintf "green@%d" n | None -> Printf.sprintf ">%d" cap in
      let tok = match c.tokens with Some n -> string_of_int n | None -> "-" in
      let h = if c.hidden_tests_pass = Some true then "hidden pass" else "hidden fail" in
      Printf.sprintf "%s  %s  %-7s%s  tokens %s  %s" c.task c.model lang it tok h

let met_text = function Some true -> "met" | Some false -> "NOT met" | None -> "n/a"

let bar_text (b : bar) =
  Printf.sprintf "bar %s: nl %s ocaml %s \xe2\x86\x92 %s (%d tasks)"
    (match b.model with Some m -> m | None -> "overall")
    (med_text b.nl_median) (med_text b.ocaml_median) (met_text b.met) b.tasks

(* ---- RESULTS ---- *)

let cap_tags = [ "plain"; "modules"; "errors"; "refinements"; "parallel"; "interop"; "invariants" ]
let dash = "\xe2\x80\x94"
let row cols = "| " ^ String.concat " | " cols ^ " |\n"
let table header rows = row header ^ row (List.map (fun _ -> "---") header) ^ String.concat "" (List.map row rows)
let yes_no = function Some true -> "yes" | Some false -> "no" | None -> "n/a"
let frac k n = Printf.sprintf "%d/%d" k n
let sorted_uniq l = List.sort_uniq compare l
let ok_cells cs = List.filter (fun c -> c.error = None) cs
let scores cs = List.map (fun c -> score c.iterations_to_green) cs
let hidden_k cs = List.length (List.filter (fun c -> c.hidden_tests_pass = Some true) cs)
let green_k cs = List.length (List.filter (fun c -> c.iterations_to_green <> None) cs)

let results_md m cells bars =
  let b = Buffer.create 4096 in
  let add = Buffer.add_string b in
  let lang_cells model lang = List.filter (fun c -> c.model = model && c.lang = lang) cells in
  let ln = Bench_task.lang_name in
  let langs = m.langs in
  add (Printf.sprintf "# nl bench-agent \xe2\x80\x94 results, %s\n\n" m.date);
  (* Procedure *)
  add "## Procedure\n\n";
  let item k v = add (Printf.sprintf "- %s: %s\n" k v) in
  item "Compiler commit" m.commit;
  item "Driver" m.driver;
  item "Models" (String.concat ", " m.models);
  item "Languages" (String.concat ", " (List.map ln langs));
  item "Iteration cap" (string_of_int m.iterations);
  item "Tasks" (Printf.sprintf "%d (set digest %s)" m.task_count m.set_digest);
  item "nl page" (Printf.sprintf "`nl vocab --core`, SHA-256 %s" m.nl_page_sha);
  item "OCaml page" (Printf.sprintf "`pages/ocaml.md` of the run, SHA-256 %s" m.ocaml_page_sha);
  item "Command" (Printf.sprintf "`%s`" m.command);
  if m.base_urls <> [] then
    item "Base URL" (String.concat ", " (List.map (fun (k, u) -> Printf.sprintf "%s \xe2\x86\x92 %s" k u) m.base_urls));
  Option.iter (item "Isolation") m.isolation;
  Option.iter (fun w -> item "Wall time" (Printf.sprintf "%.1f s" w)) m.wall_s;
  Option.iter
    (fun c ->
      item "Total cost"
        (if m.cost_excluded = [] then Printf.sprintf "$%.4f" c
         else Printf.sprintf "$%.4f (models over a base URL excluded: %s)" c (String.concat ", " m.cost_excluded)))
    m.cost_usd;
  (* the invariants track gets its own section; an I-only run has no bar and no main table, only one
     line saying so *)
  let is_inv c = Bench_task.has_invariants c.tags in
  let inv_cells = List.filter is_inv cells in
  let plain_cells = List.filter (fun c -> not (is_inv c)) cells in
  let no_plain = plain_cells = [] && inv_cells <> [] in
  (* Bar *)
  if no_plain then add "\nNo plain tasks in this run.\n"
  else begin
    add "\n## Bar (05 \xc2\xa75)\n\n";
    if bars = [] then add "Not computed: the bar needs both languages.\n"
    else begin
      add
        (table
           [ "Model"; "nl median"; "OCaml median"; "Tasks counted"; "Met" ]
           (List.map
              (fun (x : bar) ->
                [
                  (match x.model with Some s -> s | None -> "overall");
                  med_text x.nl_median;
                  med_text x.ocaml_median;
                  string_of_int x.tasks;
                  yes_no x.met;
                ])
              bars));
      add "\n";
      List.iter (fun x -> add (Printf.sprintf "- %s\n" (bar_text x))) bars
    end
  end;
  (* By model and language *)
  let by_model_lang cs_all =
    table
       [ "Model"; "Lang"; "Median iterations (all tasks)"; "Green \xe2\x89\xa4 cap"; "Hidden pass"; "Mean tokens"; "Total tokens"; "Cache read"; "Billed-equiv tokens"; "Warnings"; "Contracts" ]
       (List.concat_map
          (fun model ->
            List.map
              (fun lang ->
                let cs = ok_cells (List.filter (fun c -> c.model = model && c.lang = lang) cs_all) in
                let toks = List.filter_map (fun c -> c.tokens) cs in
                let n = List.length cs in
                [
                  model;
                  ln lang;
                  med_text (median (scores cs));
                  frac (green_k cs) n;
                  frac (hidden_k cs) n;
                  (if toks = [] then "-" else Printf.sprintf "%.0f" (float_of_int (List.fold_left ( + ) 0 toks) /. float_of_int (List.length toks)));
                  (if toks = [] then "-" else string_of_int (List.fold_left ( + ) 0 toks));
                  (if toks = [] then "-" else string_of_int (List.fold_left (fun a c -> a + c.cache_read) 0 (List.filter (fun c -> c.tokens <> None) cs)));
                  (if toks = [] then "-" else Printf.sprintf "%.0f" (billed_equiv cs));
                  (if lang = Bench_task.Nl then string_of_int (List.fold_left (fun a c -> a + c.warnings) 0 cs) else "-");
                  (if lang = Bench_task.Nl then
                     Printf.sprintf "%d/%d" (List.fold_left (fun a c -> a + c.contracts.contracted) 0 cs) (List.fold_left (fun a c -> a + c.contracts.fns) 0 cs)
                   else "-");
                ])
              langs)
          m.models)
  in
  if not no_plain then begin
    add "\n## By model and language\n\n";
    add (by_model_lang plain_cells)
  end;
  if inv_cells <> [] then begin
    add "\n## Invariants track\n\n";
    add (by_model_lang inv_cells)
  end;
  (* By tag *)
  add "\n## By tag\n\n";
  add
    (table
       [ "Tag"; "Model"; "nl median"; "OCaml median"; "nl hidden"; "OCaml hidden" ]
       (List.concat_map
          (fun tag ->
            if not (List.exists (fun c -> List.mem tag c.tags) cells) then []
            else
              List.map
                (fun model ->
                  let sel lang = ok_cells (List.filter (fun c -> List.mem tag c.tags) (lang_cells model lang)) in
                  let hid lang = let cs = sel lang in frac (hidden_k cs) (List.length cs) in
                  [ tag; model; med_text (median (scores (sel Bench_task.Nl))); med_text (median (scores (sel Bench_task.Ocaml))); hid Bench_task.Nl; hid Bench_task.Ocaml ])
                m.models)
          cap_tags));
  (* Per task *)
  add "\n## Per task\n";
  let task_ids = sorted_uniq (List.map (fun c -> c.task) cells) in
  List.iter
    (fun model ->
      add (Printf.sprintf "\n### %s\n\n" model);
      let find id lang = List.find_opt (fun c -> c.task = id && c.model = model && c.lang = lang) cells in
      let iter_s = function
        | None -> dash
        | Some c when c.error <> None -> dash
        | Some c -> ( match c.iterations_to_green with Some n -> string_of_int n | None -> Printf.sprintf ">%d" m.iterations)
      in
      let hid_s = function
        | Some { error = None; hidden_tests_pass = Some h; _ } -> if h then "pass" else "fail"
        | _ -> dash
      in
      let tok_s = function
        | Some { error = None; tokens = Some n; _ } -> string_of_int n
        | Some { error = None; tokens = None; _ } -> "-"
        | _ -> dash
      in
      let rows =
        List.filter_map
          (fun id ->
            let n = find id Bench_task.Nl and o = find id Bench_task.Ocaml in
            let tags = match (n, o) with Some c, _ | None, Some c -> c.tags | None, None -> [] in
            if n = None && o = None then None
            else Some [ id; String.concat ", " tags; iter_s n; iter_s o; hid_s n; hid_s o; tok_s n; tok_s o ])
          task_ids
      in
      add (table [ "Task"; "Tags"; "nl iter"; "OCaml iter"; "nl hidden"; "OCaml hidden"; "nl tokens"; "OCaml tokens" ] rows))
    m.models;
  (* Diagnostics *)
  add "\n## nl diagnostics hit\n\n";
  let nl_cells = List.filter (fun c -> c.lang = Bench_task.Nl) cells in
  let codes = sorted_uniq (List.concat_map (fun c -> List.map fst c.codes) nl_cells) in
  let stats =
    List.map
      (fun code ->
        let counts = List.filter_map (fun c -> List.assoc_opt code c.codes) nl_cells in
        (code, List.fold_left ( + ) 0 counts, List.length counts))
      codes
    |> List.sort (fun (c1, n1, _) (c2, n2, _) -> if n1 <> n2 then compare n2 n1 else compare c1 c2)
  in
  add (table [ "Code"; "Count"; "Cells" ] (List.map (fun (c, n, k) -> [ c; string_of_int n; string_of_int k ]) stats));
  (* Failures *)
  add "\n## Failures\n\n### No code block\n\n";
  List.iter
    (fun model ->
      List.iter
        (fun lang ->
          let n = List.fold_left (fun a c -> a + c.no_block) 0 (lang_cells model lang) in
          add (Printf.sprintf "- %s %s: %d\n" model (ln lang) n))
        langs)
    m.models;
  add "\n### Driver errors\n\n";
  let errs = List.filter_map (fun c -> Option.map (fun e -> (c, e)) c.error) cells in
  if errs = [] then add "none\n"
  else List.iter (fun (c, e) -> add (Printf.sprintf "- %s %s %s: %s\n" c.task c.model (ln c.lang) e)) errs;
  add "\n### Compiler faults\n\n";
  let faulty = List.filter (fun c -> c.faults > 0) cells in
  if faulty = [] then add "none\n"
  else List.iter (fun c -> add (Printf.sprintf "- %s %s %s: %d iteration(s) exited 3 or 4\n" c.task c.model (ln c.lang) c.faults)) faulty;
  (* Limits *)
  add
    "\n## Limits\n\n\
     - One run: there is no variance estimate.\n\
     - The models are not deterministic; a second run can give other numbers.\n\
     - The one-page pages are the only documentation the models see.\n\
     - A median counts a cell that was not green within the cap as one worse than the cap (9).\n\
     - Cells with a driver error are excluded from medians and bars, together with their paired cell.\n\
     - The bar is a median over the bar tasks (no refinements, parallel or invariants tag): the per-task iterations, \
     green counts and tokens in the tables above can differ between the languages while the bar is met.\n\
     - Tasks tagged parallel are not checked for actual parallelism: a sequential solution passes their hidden tests.\n\
     - A task asking for a closed error type accepts an nl closed error row where OCaml must use a nominal variant.\n\
     - A cell reloaded from a `--deterministic` run contributes no `cost_usd`, so the cost total can under-count \
     after a resume.\n\
     - Hidden tests compare behaviour only: structure a task text asks for (e.g. \"a single match with a guard\") \
     is not checked.\n\
     - Billed-equiv tokens count a cache read at 0.1× an input token for every provider, whatever the provider charges; Mean and Total tokens are raw.\n\
     - This report does not analyse page gaps; the cells' `iter-N.txt` files show them.\n";
  if List.exists is_inv cells then
    add
      "- The 05 \xc2\xa75 bar is not applied to the invariants track.\n\
       - A hidden proof client can rely on a solution's `ensures`, result refinements and sig invariants, not on its `requires`; a prescribed `requires` shows only in the Contracts column.\n";
  if m.base_urls <> [] then
    add
      "- Cost is not reported for a model run over a base URL (the CLI prices every provider's tokens at Anthropic rates).\n";
  if m.isolation <> None then
    add
      "- Isolation is measured once per model by `--probe` before a real run, not on every call.\n";
  (* Artefacts *)
  add "\n## Artefacts\n\n";
  let id_pat = match (plain_cells, inv_cells) with _, [] -> "T<nn>" | [], _ -> "I<nn>" | _ -> "T<nn>|I<nn>" in
  add
    (Printf.sprintf
       "Per-cell records are under `%s/<model>-<lang>/%s/`: `iter-N.reply`, `iter-N.nl|ml`, `iter-N.txt`, `iter-N.prompt` (the system and user prompt sent), `iter-N.error` (driver failures only), `hidden.txt` and `run.json`.\n"
       (Filename.concat m.out m.date) id_pat);
  Option.iter
    (fun d ->
      add
        (Printf.sprintf
           "Every reply is recorded under `%s/%s/<model>/<lang>/` (`iter-N.reply`, `iter-N.usage.json`, `iter-N.error`); `--driver replay --replay %s` replays it.\n"
           d id_pat d))
    m.record;
  Option.iter (fun n -> add (n ^ "\n")) m.artefacts_note;
  Buffer.contents b
