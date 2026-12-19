(* nl bench-agent: the one-page summary is complete and stays one page. *)
open Nl

let has s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let has_after s pre ok =
  let n = String.length s and m = String.length pre in
  let rec go i = i + m < n && ((String.sub s i m = pre && ok s.[i + m]) || go (i + 1)) in
  go 0

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0
let write path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)

(* The fenced block after "## 7." in spec 02, plus the final newline. *)
let spec_page () =
  let lines = String.split_on_char '\n' (Run.read "spec/02-surface.md") in
  let rec skip = function
    | [] -> failwith "02 §7 not found"
    | l :: r when String.starts_with ~prefix:"## 7." l -> r
    | _ :: r -> skip r
  in
  let rec fence = function
    | [] -> failwith "no fence in 02 §7"
    | l :: r when String.starts_with ~prefix:"```" l -> r
    | _ :: r -> fence r
  in
  let rec body acc = function
    | [] -> failwith "unterminated fence"
    | l :: _ when String.starts_with ~prefix:"```" l -> List.rev acc
    | l :: r -> body (l :: acc) r
  in
  String.concat "\n" (body [] (fence (skip lines))) ^ "\n"

let init_page () =
  Run.register "bench: page: 02 §7 equals Vocab_core.text" (fun () ->
      Run.eq ~show:Fun.id (spec_page ()) Vocab_core.text);
  Run.register "bench: page: one page" (fun () ->
      let p = Vocab_core.text in
      let ls = String.split_on_char '\n' (String.sub p 0 (String.length p - 1)) in
      let widest = List.fold_left (fun a l -> max a (String.length l)) 0 ls in
      Printf.printf "  (page: %d lines, %d bytes, widest %d)\n" (List.length ls) (String.length p) widest;
      if List.length ls > 35 then failwith "more than 35 lines";
      if String.length p > 3800 then failwith "more than 3800 bytes";
      if widest > 147 then failwith "a line is wider than 147 columns");
  Run.register "bench: page: no comment, line 1, example and the refusal named" (fun () ->
      let p = Vocab_core.text in
      let _, errs = Lexer.tokenize ~file:"page" p in
      if List.exists (fun (c, _, _) -> c = "parse/comment") errs then failwith "the page has a ; outside a string";
      Run.eq ~show:Fun.id (List.hd (String.split_on_char '\n' p))
        "nl in one page. S-expressions. () forms  [] lists  {} records/refinements. No comments: say it as a type, contract or test";
      if not (has p "(example ") then failwith "the page lacks (example ..)";
      if not (has p "\";\" outside a string is parse/comment") then failwith "the page lacks the ; refusal");
  Run.register "bench: page: names every required form" (fun () ->
      let p = Vocab_core.text in
      let need = ref [] in
      let chk n b = if not b then need := n :: !need in
      List.iter
        (fun s -> chk s (has p s))
        [ "(functor "; "(import "; "(ocaml \""; "Par."; "(parallel "; "(measure "; "(len "; "get!"; "chr?"; "(^ "; "String.concat" ];
      chk "(module N (F Arg))" (has p "(module " && has p "(F Arg)");
      chk "(sig NAME" (has_after p "(sig " (fun c -> c >= 'A' && c <= 'Z'));
      if !need <> [] then failwith ("page lacks: " ^ String.concat ", " (List.rev !need)));
  Run.register "bench: page: size bounds and the contract lines" (fun () ->
      let p = Vocab_core.text in
      let ls = String.split_on_char '\n' (String.sub p 0 (String.length p - 1)) in
      let widest = List.fold_left (fun m l -> max m (String.length l)) 0 ls in
      Printf.printf "  (page: %d lines, %d bytes, widest %d)\n" (List.length ls) (String.length p) widest;
      if List.length ls > 35 then failwith "more than 35 lines";
      if String.length p > 3800 then failwith "more than 3800 bytes";
      if widest > 147 then failwith "a line is wider than 147";
      let need = ref [] in
      List.iter
        (fun s -> if not (has p s) then need := s :: !need)
        [ "[each recursive call: 0 <= e' < e]"; "no && || infix: prefix only"; "(Array.of_list [1 2])";
          "(List.stable_sort compare l)"; "(String.map f s)"; "(List.hd? l)"; "(div? a b)";
          "business ints:"; "nl check --strict:"; "(measure m ((x : T)) : int (match x (pat e) ..))" ];
      if !need <> [] then failwith ("page lacks: " ^ String.concat ", " (List.rev !need));
      if has p "tools:" then failwith "the page has a tools: line");
  Run.register "bench: page: every example checks" (fun () ->
      if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)"
      else begin
        let lines = String.split_on_char '\n' Vocab_core.text in
        (* Whole-token stubs outside string literals. *)
        let stub s =
          let b = Buffer.create (String.length s) and tok = Buffer.create 8 in
          let flush () =
            let t = Buffer.contents tok in
            Buffer.clear tok;
            Buffer.add_string b
              (match t with "T" | "U" | "R" -> "int" | "body" | "expr" -> "0" | t -> t)
          in
          let instr = ref false and esc = ref false in
          String.iter
            (fun c ->
              if !instr then begin
                Buffer.add_char b c;
                if !esc then esc := false else if c = '\\' then esc := true else if c = '"' then instr := false
              end
              else if c = '"' then (flush (); Buffer.add_char b c; instr := true)
              else if String.contains " \t()[]{}" c then (flush (); Buffer.add_char b c)
              else Buffer.add_char tok c)
            s;
          flush ();
          Buffer.contents b
        in
        (* The balanced top-level forms of one page line, cut by the reader. *)
        let forms_of line =
          let r = Reader.read_string ~file:"page" line in
          List.filter_map
            (fun (t : Sexp.top) ->
              match t.form.node with
              | Sexp.List (Sexp.Paren, _) ->
                  Some (String.sub line t.form.span.start.off (t.form.span.stop.off - t.form.span.start.off))
              | _ -> None)
            r.tops
        in
        let starts p l = String.starts_with ~prefix:p l in
        let heads = [ "(fn"; "(val"; "(type"; "(module"; "(sig"; "(functor"; "(import" ] in
        let decl = List.filter (fun l -> List.exists (fun h -> starts h l) heads) lines in
        let test_forms = List.concat_map forms_of (List.filter (starts "test:") lines) in
        let is_chain f = starts "(sig " f || starts "(functor " f || starts "(module N " f in
        let singles = List.filter (fun l -> not (is_chain l)) (List.concat_map forms_of decl) in
        let chain = List.filter is_chain (List.concat_map forms_of decl) in
        let prefix = "(fn f ((x : int)) : int (+ x 1))\n" in
        let jobs =
          List.map (fun f -> (f, f)) singles
          @ List.map (fun f -> (f, prefix ^ f)) test_forms
          @ [ (String.concat " " chain, "(module Arg (type t int) (val zero : t 0))\n" ^ String.concat "\n" chain) ]
        in
        let n = List.length singles + List.length test_forms + List.length chain in
        Printf.printf "  (page: %d forms extracted)\n" n;
        if n < 13 then failwith (Printf.sprintf "only %d forms extracted" n);
        let o = { (Driver.default_opts ()) with format = Json; deterministic = true; refine = true } in
        let bad =
          List.filter_map
            (fun (label, src) ->
              let d = Testlib.temp_dir "nl-page" "" in
              write (Filename.concat d "f.nli") "(val x : int)\n";
              let f = Filename.concat d "f.nl" in
              write f (stub src ^ "\n");
              let ds, _, _ = Driver.check_files o [ f ] in
              if Driver.exit_code ds o = 0 then None
              else Some (label ^ " => " ^ String.concat "," (List.map (fun (x : Diag.t) -> x.code) ds)))
            jobs
        in
        if bad <> [] then failwith ("page examples do not check: " ^ String.concat "; " bad)
      end)
(* ---- the task tree, the prompt template, reply extraction ---- *)

let tree () = Filename.concat (Run.repo_root ()) "nl/tests/unit/bench/tree"
let prompt_file n = Run.read ("nl/tests/unit/bench/prompts/" ^ n)
let str_list l = "[" ^ String.concat ";" l ^ "]"

let usage_msg f =
  match f () with
  | exception Tools.Usage m -> m
  | _ -> failwith "expected Tools.Usage"

let copy_tree () =
  let d = Testlib.temp_dir "nl-bench-tree" "" in
  if Sys.command (Printf.sprintf "cp -r %s/. %s" (Filename.quote (tree ())) (Filename.quote d)) <> 0 then failwith "cp";
  d

let load_task d id =
  List.find (fun (t : Bench_task.t) -> t.id = id) (Bench_task.load_all d)

let init_tree_prompt () =
  let t01 () = load_task (tree ()) "T01" and t14 () = load_task (tree ()) "T14" in
  Run.register "bench: task: the unit tree loads" (fun () ->
      let ts = Bench_task.load_all (tree ()) in
      Run.eq ~show:str_list (List.map (fun (t : Bench_task.t) -> t.id) ts) [ "T01"; "T14" ];
      let a = t01 () and b = t14 () in
      Run.eq ~show:str_list b.tags [ "errors" ];
      Run.eq ~show:str_list a.tags [ "plain" ];
      Run.eq ~show:string_of_int (Bench_task.hidden_count a Nl) 3;
      Run.eq ~show:string_of_int (Bench_task.hidden_count a Ocaml) 3;
      Run.eq ~show:string_of_int (Bench_task.hidden_count b Nl) 8;
      Run.eq ~show:string_of_int (Bench_task.hidden_count b Ocaml) 8;
      Run.eq ~show:string_of_bool (Bench_task.in_bar a) true;
      Run.eq ~show:string_of_bool (Bench_task.in_bar b) true;
      Run.eq ~show:Fun.id (Bench_task.text_for b Nl) b.shared;
      Run.eq ~show:Fun.id (Bench_task.text_for b Ocaml) b.shared;
      Run.eq ~show:Fun.id a.title "length : list a -> int";
      if a.nlis <> [] then failwith "T01 has no given/*.nli";
      Run.eq ~show:string_of_int (String.length (Bench_task.set_digest ts)) 64);
  Run.register "bench: task: select" (fun () ->
      let ts = Bench_task.load_all (tree ()) in
      let ids spec = List.map (fun (t : Bench_task.t) -> t.id) (Bench_task.select spec ts) in
      Run.eq ~show:str_list (ids (Some "T14,T01-T01")) [ "T01"; "T14" ];
      Run.eq ~show:str_list (ids (Some "T14,T14")) [ "T14" ];
      Run.eq ~show:str_list (ids None) [ "T01"; "T14" ];
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.select (Some "T99") ts)) "--tasks: unknown task T99";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.select (Some "T01-T99") ts)) "--tasks: unknown task T99");
  Run.register "bench: task: malformed trees are usage errors" (fun () ->
      let d = copy_tree () in
      Sys.remove (Filename.concat d "tasks/T01/hidden.ml");
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d)) "tasks/T01: missing hidden.ml";
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/tags") "plain fast\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d)) "tasks/T01: unknown tag fast";
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/task.md") "length\n\ntext\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d))
        "tasks/T01: task.md must start with \"# T01. <title>\"";
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/tags") "\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d)) "tasks/T01: tags is empty";
      Run.eq ~show:Fun.id
        (usage_msg (fun () -> Bench_task.read_tree_file "/nonexistent/x"))
        "/nonexistent/x: cannot read");
  Run.register "bench: task: the digest changes with any file" (fun () ->
      let d = copy_tree () in
      let base = t01 () in
      Run.eq ~show:Fun.id (load_task d "T01").digest base.digest;
      let p = Filename.concat d "tasks/T01/ref.ml" in
      write p (In_channel.with_open_bin p In_channel.input_all ^ " ");
      if (load_task d "T01").digest = base.digest then failwith "digest unchanged after editing ref.ml";
      Run.eq ~show:Fun.id (Bench_task.digest base) base.digest);
  Run.register "bench: task: sections are split by language" (fun () ->
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/task.md")
        "# T01. x\n\nshared line\n\n## Given (nl)\nNLBODY\n\n## Given (OCaml)\nMLBODY\n";
      let t = load_task d "T01" in
      Run.eq ~show:Fun.id t.shared "shared line\n";
      let nlp = Bench_prompt.assemble Nl ~task:(Bench_task.text_for t Nl) ~previous:None in
      let mlp = Bench_prompt.assemble Ocaml ~task:(Bench_task.text_for t Ocaml) ~previous:None in
      if not (has nlp "NLBODY") || has nlp "MLBODY" then failwith "nl prompt sections";
      if not (has mlp "MLBODY") || has mlp "NLBODY" then failwith "ocaml prompt sections";
      if has nlp "hidden:" || has mlp "hidden:" then failwith "a prompt leaks hidden:");
  Run.register "bench: prompt: pinned" (fun () ->
      let task = Bench_task.text_for (t01 ()) Nl in
      let chk name got = Run.eq ~show:Fun.id got (prompt_file name) in
      chk "nl-1.txt" (Bench_prompt.assemble Nl ~task ~previous:None);
      chk "nl-3.txt"
        (Bench_prompt.assemble ~iteration:3 Nl ~task
           ~previous:(Some (Some "(fn …)\n", "solution.nl:1:1 error …\n")));
      chk "ocaml-1.txt" (Bench_prompt.assemble Ocaml ~task ~previous:None);
      chk "ocaml-3.txt"
        (Bench_prompt.assemble ~iteration:3 Ocaml ~task
           ~previous:(Some (Some "let rec length l = …\n", "File \"solution.ml\", line 1: Error …\n")));
      Run.eq ~show:string_of_int Bench_prompt.max_prompt (96 * 1024));
  Run.register "bench: prompt: placeholder, cap and leaks" (fun () ->
      let task = "T\n" in
      let p = Bench_prompt.assemble Nl ~task ~previous:(Some (None, Bench_prompt.no_block 0)) in
      if not (has p "(your previous reply had no usable code block)") then failwith "placeholder";
      if not (has p "no code block: the reply must contain exactly one fenced code block (found 0)") then failwith "no_block";
      let line = String.make 99 'x' ^ "\n" in
      let big = String.concat "" (List.init 200 (fun _ -> line)) in
      let c = Bench_prompt.cap 8192 big in
      let suffix = "… (truncated)" in
      if not (String.ends_with ~suffix c) then failwith "cap suffix";
      let body = String.sub c 0 (String.length c - String.length suffix) in
      if String.length body > 8192 then failwith "cap too long";
      if body = "" || body.[String.length body - 1] <> '\n' then failwith "cap not at a line boundary";
      Run.eq ~show:Fun.id (Bench_prompt.cap 8192 "short\n") "short\n";
      let p = Bench_prompt.assemble Ocaml ~task ~previous:(Some (Some "f\n", big)) in
      if not (has p suffix) then failwith "truncation shown in the prompt";
      if has p "hidden:" then failwith "leak");
  Run.register "bench: prompt: extract" (fun () ->
      let show = function Ok s -> "Ok " ^ String.escaped s | Error k -> "Error " ^ string_of_int k in
      let e name input want = Run.eq ~show:(fun r -> name ^ ": " ^ show r) (Bench_prompt.extract input) want in
      e "none" "just prose\n" (Error 0);
      e "plain" "a\n```\nx\n```\nb\n" (Ok "x\n");
      e "info" "```nl\nx\n```" (Ok "x\n");
      e "two" "```\na\n```\n```ocaml\nb\n```\n" (Error 2);
      e "long fence" "````\n```\ninner\n```\n````\n" (Ok "```\ninner\n```\n");
      e "3 spaces" "   ```\nx\n   ```\n" (Ok "x\n");
      e "4 spaces" "    ```\nx\n    ```\n" (Error 0);
      e "unclosed" "```\nx\n" (Error 0);
      e "unclosed after closed" "```\nx\n```\n```\ny\n" (Error 1);
      e "crlf" "```nl\r\nx\r\ny\r\n```\r\n" (Ok "x\ny\n");
      e "trailing blank lines" "```\nx\n\n\n```\n" (Ok "x\n");
      e "empty block" "```\n```\n" (Ok "\n");
      Run.eq ~show:Fun.id (Bench_prompt.checker_cmd (load_task (tree ()) "T01") Nl) "nl check --format text solution.nl";
      Run.eq ~show:Fun.id (Bench_prompt.checker_cmd (load_task (tree ()) "T01") Ocaml) "ocamlfind ocamlopt -c solution.ml")

(* ---- hidden_count on test-io, in_bar, nlis ---- *)

let init_hidden_count () =
  Run.register "bench: task: synthetic hidden_count, in_bar and nlis" (fun () ->
      let d = copy_tree () in
      let t = Filename.concat d "tasks/T01" in
      write (Filename.concat t "hidden.nl")
        "(test \"hidden: a\" (assert true))\n(test-io \"hidden: b\" (assert true))\n(test-io \"hidden: c\" (assert true))\n";
      write (Filename.concat t "tags") "refinements\n";
      Unix.mkdir (Filename.concat t "given") 0o755;
      write (Filename.concat t "given/x.nli") "(val x : int)\n";
      let a = load_task d "T01" in
      Run.eq ~show:string_of_int (Bench_task.hidden_count a Nl) 3;
      Run.eq ~show:string_of_bool (Bench_task.in_bar a) false;
      Run.eq ~show:str_list a.nlis [ "given/x.nli" ];
      write (Filename.concat t "tags") "plain parallel\n";
      Run.eq ~show:string_of_bool (Bench_task.in_bar (load_task d "T01")) false)

(* ---- bar maths, NDJSON, text and RESULTS ---- *)

let cell ?(tokens = None) ?(hidden = Some true) ?(error = None) ?(codes = []) ?(tags = [ "plain" ]) ?(no_block = 0)
    ?(faults = 0) ?(cache_read = 0) ?(warnings = 0) ?(contracts = Contracts.zero) task model lang iter : Bench_report.cell =
  { task; model; lang; iterations_to_green = iter; tokens; cache_read; hidden_tests_pass = hidden; error; codes; tags; no_block; faults; warnings; contracts }

let opt_f = function None -> "None" | Some f -> Printf.sprintf "Some %g" f
let opt_b = function None -> "None" | Some b -> Printf.sprintf "Some %b" b
let json c = Yojson.Safe.to_string c

let init_report () =
  let open Bench_task in
  Run.register "bench: stats: median and score" (fun () ->
      let m l = Run.eq ~show:opt_f (Bench_stats.median l) in
      m [] None;
      m [ 3 ] (Some 3.);
      m [ 1; 2 ] (Some 1.5);
      m [ 1; 9; 2; 9 ] (Some 5.5);
      Run.eq ~show:string_of_int (Bench_stats.score None) 9;
      Run.eq ~show:string_of_int (Bench_stats.score (Some 4)) 4);
  Run.register "bench: stats: bar" (fun () ->
      let both t m a b = [ cell ~tags:t "T01" m Nl a; cell ~tags:t "T01" m Ocaml b ] in
      let chk name (b : Bench_stats.bar) nl oc met tasks =
        Run.eq ~show:opt_f b.nl_median nl;
        Run.eq ~show:opt_f b.ocaml_median oc;
        Run.eq ~show:(fun x -> name ^ " " ^ opt_b x) b.met met;
        Run.eq ~show:(fun x -> name ^ " tasks " ^ string_of_int x) b.tasks tasks
      in
      (* refinements task not counted *)
      let cs = both [ "plain" ] "m" (Some 1) (Some 2) @ List.map (fun c -> { c with Bench_report.task = "T02"; tags = [ "refinements" ] }) (both [ "plain" ] "m" None None) in
      chk "refinements" (Bench_stats.bar cs ~model:(Some "m")) (Some 1.) (Some 2.) (Some true) 1;
      let cs = [ cell "T01" "m" Nl (Some 1); cell "T01" "m" Ocaml (Some 1); cell "T02" "m" Nl (Some 3);
                 cell ~hidden:None ~error:(Some "driver: x") "T02" "m" Ocaml None ] in
      chk "error pair" (Bench_stats.bar cs ~model:(Some "m")) (Some 1.) (Some 1.) (Some true) 1;
      let cs = both [ "plain" ] "m" None None in
      chk "all null" (Bench_stats.bar cs ~model:(Some "m")) (Some 9.) (Some 9.) (Some true) 1;
      let cs = both [ "plain" ] "a" (Some 1) (Some 2) @ both [ "plain" ] "b" (Some 3) (Some 1) in
      (match Bench_stats.bars cs ~models:[ "a"; "b" ] ~both_langs:true with
      | [ a; b; o ] ->
          chk "a" a (Some 1.) (Some 2.) (Some true) 1;
          chk "b" b (Some 3.) (Some 1.) (Some false) 1;
          chk "overall" o (Some 2.) (Some 1.5) (Some false) 2;
          Run.eq a.model (Some "a");
          Run.eq o.model None
      | _ -> failwith "three bars");
      let cs = both [ "refinements" ] "a" (Some 1) (Some 1) @ both [ "plain" ] "b" (Some 1) (Some 1) in
      (match Bench_stats.bars cs ~models:[ "a"; "b" ] ~both_langs:true with
      | [ a; b; o ] ->
          chk "a none" a None None None 0;
          chk "b" b (Some 1.) (Some 1.) (Some true) 1;
          chk "overall none" o (Some 1.) (Some 1.) None 1
      | _ -> failwith "three bars");
      Run.eq ~show:string_of_int (List.length (Bench_stats.bars cs ~models:[ "a" ] ~both_langs:false)) 0);
  let green = cell ~tokens:(Some 4210) "T01" "m" Nl (Some 1) in
  let over = cell ~hidden:(Some false) "T01" "m" Ocaml None in
  let notok = cell ~tokens:None "T02" "m" Nl (Some 2) in
  let err = cell ~hidden:None ~error:(Some "driver: x") "T02" "m" Ocaml None in
  Run.register "bench: report: cell and bar bytes" (fun () ->
      let e name got want = Run.eq ~show:(fun s -> name ^ ": " ^ s) got want in
      e "green" (json (Bench_report.cell_json green))
        "{\"task\":\"T01\",\"model\":\"m\",\"lang\":\"nl\",\"iterations_to_green\":1,\"tokens\":4210,\"hidden_tests_pass\":true}";
      e "over" (json (Bench_report.cell_json over))
        "{\"task\":\"T01\",\"model\":\"m\",\"lang\":\"ocaml\",\"iterations_to_green\":null,\"tokens\":null,\"hidden_tests_pass\":false}";
      e "notok" (json (Bench_report.cell_json notok))
        "{\"task\":\"T02\",\"model\":\"m\",\"lang\":\"nl\",\"iterations_to_green\":2,\"tokens\":null,\"hidden_tests_pass\":true}";
      e "err" (json (Bench_report.cell_json err))
        "{\"task\":\"T02\",\"model\":\"m\",\"lang\":\"ocaml\",\"iterations_to_green\":null,\"tokens\":null,\"hidden_tests_pass\":null,\"error\":\"driver: x\"}";
      let b : Bench_report.bar = { model = Some "m"; nl_median = Some 1.; ocaml_median = Some 1.5; met = Some true; tasks = 23 } in
      e "bar" (json (Bench_report.bar_json b))
        "{\"bar\":{\"model\":\"m\",\"nl_median\":1,\"ocaml_median\":1.5,\"met\":true,\"tasks\":23}}";
      e "overall" (json (Bench_report.bar_json { b with model = None; nl_median = None; met = None }))
        "{\"bar\":{\"model\":null,\"nl_median\":null,\"ocaml_median\":1.5,\"met\":null,\"tasks\":23}}";
      e "summary" (json (Bench_report.summary_json ~cells:120 ~errors:0 ~results:"tree/RESULTS-2026-01-01.md"))
        "{\"summary\":{\"cells\":120,\"errors\":0,\"results\":\"tree/RESULTS-2026-01-01.md\",\"ok\":true}}");
  Run.register "bench: report: text lines" (fun () ->
      let e name got want = Run.eq ~show:(fun s -> name ^ ": " ^ s) got want in
      let t = Bench_report.text_line ~cap:8 in
      e "green" (t green) "T01  m  nl     green@1  tokens 4210  hidden pass";
      e "over" (t over) "T01  m  ocaml  >8  tokens -  hidden fail";
      e "notok" (t notok) "T02  m  nl     green@2  tokens -  hidden pass";
      e "err" (t err) "T02  m  ocaml  error: driver: x";
      let b : Bench_report.bar = { model = Some "m"; nl_median = None; ocaml_median = Some 1.5; met = None; tasks = 0 } in
      e "bar" (Bench_report.bar_text b) "bar m: nl - ocaml 1.5 \xe2\x86\x92 n/a (0 tasks)";
      e "overall" (Bench_report.bar_text { b with model = None; nl_median = Some 1.; met = Some false })
        "bar overall: nl 1 ocaml 1.5 \xe2\x86\x92 NOT met (0 tasks)");
  Run.register "bench: report: results_md" (fun () ->
      let cells =
        [
          cell ~tokens:(Some 100) "T01" "m" Nl (Some 1);
          cell ~tokens:(Some 200) "T01" "m" Ocaml (Some 2);
          cell ~tokens:(Some 300) ~hidden:(Some false) ~tags:[ "errors" ] ~no_block:1 ~faults:1
            ~codes:[ ("type/mismatch", 2); ("syntax/parse", 1) ] "T02" "m" Nl None;
          cell ~tags:[ "errors" ] "T02" "m" Ocaml (Some 1);
        ]
      in
      let meta : Bench_report.meta =
        { date = "2026-01-01"; commit = "-"; driver = "null"; models = [ "m" ]; langs = [ Nl; Ocaml ]; iterations = 8;
          task_count = 2; set_digest = "SD"; nl_page_sha = "NP"; ocaml_page_sha = "OP";
          command = "nl bench-agent --driver null"; isolation = None; wall_s = None; cost_usd = None; base_urls = []; cost_excluded = []; artefacts_note = None;
          out = "tree"; record = None }
      in
      let bars = Bench_stats.bars cells ~models:[ "m" ] ~both_langs:true in
      Run.eq ~show:Fun.id (Bench_report.results_md meta cells bars) (Run.read "nl/tests/unit/bench/expected/results-small.md"));

  Run.register "bench: report: contracts and warnings columns" (fun () ->
      let meta : Bench_report.meta =
        { date = "2026-01-01"; commit = "-"; driver = "null"; models = [ "m" ]; langs = [ Nl; Ocaml ]; iterations = 8;
          task_count = 1; set_digest = "SD"; nl_page_sha = "NP"; ocaml_page_sha = "OP";
          command = "nl bench-agent --driver null"; isolation = None; wall_s = None; cost_usd = None; base_urls = []; cost_excluded = []; artefacts_note = None;
          out = "tree"; record = None }
      in
      let md cells = Bench_report.results_md meta cells (Bench_stats.bars cells ~models:[ "m" ] ~both_langs:true) in
      let s = md [ cell ~warnings:2 ~contracts:{ fns = 3; contracted = 2; refined_types = 1 } "T01" "m" Nl (Some 1); cell "T01" "m" Ocaml (Some 1) ] in
      Run.contains s "| Billed-equiv tokens | Warnings | Contracts |";
      Run.contains s "| - | 2 | 2/3 |";
      Run.contains s "| - | - | - |");
  Run.register "bench: report: cache and billed columns" (fun () ->
      let meta : Bench_report.meta =
        { date = "2026-01-01"; commit = "-"; driver = "null"; models = [ "m" ]; langs = [ Nl; Ocaml ]; iterations = 8;
          task_count = 1; set_digest = "SD"; nl_page_sha = "NP"; ocaml_page_sha = "OP";
          command = "nl bench-agent --driver null"; isolation = None; wall_s = None; cost_usd = None; base_urls = []; cost_excluded = []; artefacts_note = None;
          out = "tree"; record = None }
      in
      let md cells = Bench_report.results_md meta cells (Bench_stats.bars cells ~models:[ "m" ] ~both_langs:true) in
      let with_tokens = md [ cell ~tokens:(Some 3620) ~cache_read:2000 "T01" "m" Nl (Some 1); cell ~tokens:(Some 100) "T01" "m" Ocaml (Some 1) ] in
      Run.contains with_tokens "| Mean tokens | Total tokens | Cache read | Billed-equiv tokens |";
      Run.contains with_tokens "| 3620 | 3620 | 2000 | 1820 |";
      Run.contains with_tokens "| 100 | 100 | 0 | 100 |";
      Run.contains (md [ cell "T01" "m" Nl (Some 1); cell "T01" "m" Ocaml (Some 1) ]) "| - | - | - | - |";
      Run.contains with_tokens
        "- Billed-equiv tokens count a cache read at 0.1\xc3\x97 an input token for every provider, whatever the provider charges; Mean and Total tokens are raw.\n";
      Run.contains with_tokens "`iter-N.prompt`")

(* ---- captured children and the drivers ---- *)

let probe_json () = Run.read "nl/tests/unit/bench/probe.json"
let probe_path () = Filename.concat (Run.repo_root ()) "nl/tests/unit/bench/probe.json"

(* A fake claude: counts its calls in [d]/count, records cwd, its cwd listing and each argument
   NUL-separated to [d]/argv, fails [fails] times with api_error_status [status], then prints probe.json. *)
let fake_claude ?(fails = 0) ?(status = 429) d =
  let q = Filename.quote in
  let exe = Filename.concat d "claude" in
  write exe
    (Printf.sprintf
       "#!/bin/sh\n\
        n=$(cat %s 2>/dev/null || echo 0); n=$((n+1)); echo $n > %s\n\
        { printf '%%s\\0' \"$(pwd)\"; printf '%%s\\0' \"$(ls -A)\"; for a in \"$@\"; do printf '%%s\\0' \"$a\"; done; } > %s\n\
        if [ \"$n\" -le %d ]; then printf '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"api_error_status\":%d,\"result\":\"API Error\"}'; exit 1; fi\n\
        cat %s\n"
       (q (Filename.concat d "count")) (q (Filename.concat d "count")) (q (Filename.concat d "argv")) fails status (q (probe_path ())));
  Unix.chmod exe 0o755;
  exe

let calls d =
  let c = Filename.concat d "count" in
  if Sys.file_exists c then int_of_string (String.trim (In_channel.with_open_bin c In_channel.input_all)) else 0

let call ?(task = "T01") ?(model = "model-a") ?(lang = Bench_task.Nl) ?(iter = 1) prompt : Bench_driver.call =
  { task; model; lang; iter; system = "SYS"; prompt }

let show_tokens = function
  | None -> "None"
  | Some (t : Bench_driver.tokens) ->
      Printf.sprintf "Some {%d;%d;%d;%d;%s}" t.input t.cache_creation t.cache_read t.output (opt_f t.cost_usd)

let show_reply (r : Bench_driver.reply) =
  Printf.sprintf "{text=%S; tokens=%s; duration_ms=%s}" r.text (show_tokens r.tokens)
    (match r.duration_ms with None -> "None" | Some n -> Printf.sprintf "Some %d" n)

let show_res = function Ok r -> "Ok " ^ show_reply r | Error m -> Printf.sprintf "Error %S" m

let show_parse = function
  | Ok r -> "Ok " ^ show_reply r
  | Error (Bench_driver.Transient m) -> Printf.sprintf "Transient %S" m
  | Error (Bench_driver.Permanent m) -> Printf.sprintf "Permanent %S" m

let floats l = "[" ^ String.concat ";" (List.map (Printf.sprintf "%g") l) ^ "]"

let init_drivers () =
  Run.register "bench: proc: merged output, cwd and timeout" (fun () ->
      let d = Testlib.temp_dir "nl-bench-proc" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      let code, out = Bench_proc.run ~timeout_s:5 ~cwd:d "/bin/sh" [ "-c"; "echo a; echo b >&2; pwd; exit 3" ] in
      Run.eq ~show:(fun (c, o) -> Printf.sprintf "(%d, %S)" c o) (code, out) (3, "a\nb\n" ^ d ^ "\n");
      let t0 = Unix.gettimeofday () in
      let code, _ = Bench_proc.run ~timeout_s:1 "/bin/sh" [ "-c"; "sleep 30" ] in
      Run.eq ~show:string_of_int code 124;
      if Unix.gettimeofday () -. t0 > 3. then failwith "timeout took more than 3 s";
      let code, out = Bench_proc.run ~timeout_s:20 "/bin/sh" [ "-c"; "head -c 1000000 /dev/zero | tr '\\000' a" ] in
      Run.eq ~show:string_of_int code 0;
      Run.eq ~show:string_of_int (String.length out) 1000000;
      let code, _ = Bench_proc.run ~timeout_s:5 "/bin/sh" [ "-c"; "kill -9 $$" ] in
      Run.eq ~show:string_of_int code 137);
  Run.register "bench: proc: a flood is drained but not kept" (fun () ->
      let t0 = Unix.gettimeofday () in
      let code, out = Bench_proc.run ~timeout_s:20 "/bin/sh" [ "-c"; "yes | head -c 5000000" ] in
      if Unix.gettimeofday () -. t0 > 10. then failwith "the flood took more than 10 s";
      Run.eq ~show:string_of_int code 0;
      let m = Bench_proc.truncated_line in
      if String.length out > Bench_proc.max_output + String.length m then
        failwith (Printf.sprintf "kept %d bytes" (String.length out));
      if not (String.ends_with ~suffix:("\n" ^ m) out) then failwith "no truncated line";
      Run.eq ~show:String.escaped m "\xe2\x80\xa6 (truncated)\n";
      Run.eq ~show:String.escaped (String.sub out 0 4) "y\ny\n";
      (* exactly at the bound: nothing is cut *)
      let code, out = Bench_proc.run ~timeout_s:20 "/bin/sh" [ "-c"; "head -c 1048576 /dev/zero | tr '\\000' a" ] in
      Run.eq ~show:string_of_int code 0;
      Run.eq ~show:string_of_int (String.length out) Bench_proc.max_output;
      (* a cut inside a multi-byte character drops that character *)
      let code, out = Bench_proc.run ~timeout_s:20 "/bin/sh" [ "-c"; "head -c 1048575 /dev/zero | tr '\\000' a; printf '\\342\\202\\254 more'" ] in
      Run.eq ~show:string_of_int code 0;
      Run.eq ~show:string_of_int (String.length out) (1048575 + 1 + String.length m);
      assert (String.is_valid_utf_8 out));
  Run.register "bench: driver: claude argv" (fun () ->
      Run.eq ~show:str_list
        (Bench_driver.claude_argv ~model:"m" ~system:"S" ~prompt:"P")
        [ "-p"; "P"; "--model"; "m"; "--output-format"; "json"; "--max-turns"; "1"; "--tools"; ""; "--system-prompt";
          "S"; "--strict-mcp-config"; "--setting-sources"; "project"; "--no-session-persistence" ];
      Run.eq ~show:Fun.id Bench_prompt.base_system
        "You write complete source files. Answer with the file in one fenced code block.";
      Run.eq ~show:String.escaped (Bench_prompt.system_prompt Nl ~page:"PAGE\n")
        "You write complete source files. Answer with the file in one fenced code block.\n\n=== nl reference (one page) ===\nPAGE\n=== end of reference ===\n";
      Run.eq ~show:String.escaped (Bench_prompt.system_prompt Ocaml ~page:"PAGE\n")
        "You write complete source files. Answer with the file in one fenced code block.\n\n=== OCaml reference (one page) ===\nPAGE\n=== end of reference ===\n");
  Run.register "bench: driver: the prompt reaches claude verbatim" (fun () ->
      let d = Testlib.temp_dir "nl-bench-fake" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      let exe = fake_claude d in
      let out = Filename.concat d "argv" in
      let prompt = "'\"`$(id) $HOME \\\n" in
      let r = (Bench_driver.claude ~exe ~timeout_s:10 ()).run (call prompt) in
      (match r with Ok r -> Run.eq ~show:Fun.id r.text "pong" | Error m -> failwith ("claude: " ^ m));
      let parts = String.split_on_char '\000' (In_channel.with_open_bin out In_channel.input_all) in
      (match List.rev parts with
      | "" :: rest -> (
          match List.rev rest with
          | pwd :: listing :: args ->
              Run.eq ~show:str_list args (Bench_driver.claude_argv ~model:"model-a" ~system:"SYS" ~prompt);
              Run.eq ~show:Fun.id (List.nth args 1) prompt;
              Run.eq ~show:Fun.id listing "";
              if pwd = Sys.getcwd () || pwd = d || pwd = "" then failwith ("child cwd is not a fresh dir: " ^ pwd);
              if String.starts_with ~prefix:(Run.repo_root ()) pwd then failwith ("child cwd inside the repo: " ^ pwd);
              assert (not (Sys.file_exists pwd))
          | _ -> failwith "argv record too short")
      | _ -> failwith "argv record not NUL-terminated"));
  Run.register "bench: driver: the system prompt reaches claude verbatim" (fun () ->
      let d = Testlib.temp_dir "nl-bench-fake" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      let exe = fake_claude d in
      let recorded () =
        let parts = String.split_on_char '\000' (In_channel.with_open_bin (Filename.concat d "argv") In_channel.input_all) in
        let rec after = function "--system-prompt" :: s :: _ -> s | _ :: r -> after r | [] -> failwith "no --system-prompt" in
        after parts
      in
      let d' = Bench_driver.claude ~exe ~timeout_s:10 () in
      let system = Bench_prompt.system_prompt Nl ~page:Vocab_core.text in
      (match d'.run { (call "P") with system } with Ok _ -> () | Error m -> failwith ("claude: " ^ m));
      Run.eq ~show:String.escaped (recorded ()) system;
      (match Bench_driver.probe d' ~model:"model-a" with Ok _ -> () | Error m -> failwith ("claude: " ^ m));
      Run.eq ~show:String.escaped (recorded ()) Bench_prompt.base_system);
  Run.register "bench: driver: parse the probe" (fun () ->
      let p = probe_json () in
      let e = Run.eq ~show:show_parse in
      (match Bench_driver.parse_claude ~model:"model-a" ~exit:0 p with
      | Ok r ->
          Run.eq ~show:Fun.id r.text "pong";
          (match r.tokens with
          | Some t ->
              Run.eq ~show:string_of_int (Bench_driver.total t) 30060;
              Run.eq ~show:opt_f t.cost_usd (Some 0.005)
          | None -> failwith "no tokens")
      | r -> failwith (show_parse r));
      e (Bench_driver.parse_claude ~model:"model-c" ~exit:0 p)
        (Error (Permanent "model mismatch: model-a"));
      let api n =
        Printf.sprintf "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"api_error_status\":%d,\"result\":\"x\"}" n
      in
      let kind = function Ok _ -> "Ok" | Error (Bench_driver.Transient _) -> "Transient" | Error (Permanent _) -> "Permanent" in
      let k ~exit s = kind (Bench_driver.parse_claude ~model:"model-a" ~exit s) in
      Run.eq ~show:Fun.id (k ~exit:1 (api 429)) "Transient";
      Run.eq ~show:Fun.id (k ~exit:1 (api 529)) "Transient";
      Run.eq ~show:Fun.id (k ~exit:1 (api 401)) "Permanent";
      Run.eq ~show:Fun.id (k ~exit:1 (api 404)) "Permanent";
      Run.eq ~show:Fun.id (k ~exit:0 "not json") "Transient";
      Run.eq ~show:Fun.id (k ~exit:1 "Error: boom\n") "Transient";
      Run.eq ~show:Fun.id (k ~exit:124 "") "Transient";
      Run.eq ~show:Fun.id (k ~exit:137 "") "Transient";
      Run.eq ~show:Fun.id (k ~exit:127 "timeout: failed to run command 'claude'") "Permanent";
      let sub s = Printf.sprintf "{\"type\":\"result\",\"subtype\":%S,\"is_error\":true,\"api_error_status\":null}" s in
      Run.eq ~show:Fun.id (k ~exit:1 (sub "error_max_turns")) "Permanent";
      Run.eq ~show:Fun.id (k ~exit:1 (sub "error_during_execution")) "Transient");
  Run.register "bench: driver: retries" (fun () ->
      let go ?(prompt = "hi") ~fails ~status () =
        let d = Testlib.temp_dir "nl-bench-retry" "" in
        Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
        let exe = fake_claude ~fails ~status d in
        let slept = ref [] in
        let sleep s = slept := s :: !slept in
        let r = (Bench_driver.claude ~exe ~sleep ~timeout_s:10 ()).run (call prompt) in
        (r, List.rev !slept, calls d)
      in
      let r, s, n = go ~fails:2 ~status:429 () in
      (match r with Ok r -> Run.eq ~show:Fun.id r.text "pong" | Error m -> failwith ("expected Ok, got " ^ m));
      Run.eq ~show:floats s [ 10.; 30. ];
      Run.eq ~show:string_of_int n 3;
      let r, s, n = go ~fails:4 ~status:429 () in
      (match r with
      | Error m when String.ends_with ~suffix:" (after 4 attempts)" m -> ()
      | _ -> failwith "expected Error ending (after 4 attempts) after four 429s");
      Run.eq ~show:floats s [ 10.; 30.; 90. ];
      Run.eq ~show:string_of_int n 4;
      let r, s, n = go ~fails:1 ~status:401 () in
      (match r with Error _ -> () | Ok _ -> failwith "expected Error on 401");
      Run.eq ~show:floats s [];
      Run.eq ~show:string_of_int n 1;
      let r, s, n = go ~prompt:(String.make (100 * 1024) 'x') ~fails:0 ~status:429 () in
      Run.eq ~show:show_res r (Error "prompt exceeds 96 KiB");
      Run.eq ~show:floats s [];
      Run.eq ~show:string_of_int n 0;
      let r, s, n = go ~prompt:"a\000b" ~fails:0 ~status:429 () in
      Run.eq ~show:show_res r (Error "prompt contains NUL");
      Run.eq ~show:floats s [];
      Run.eq ~show:string_of_int n 0);
  Run.register "bench: driver: a claude that cannot run is a driver error" (fun () ->
      let d = Testlib.temp_dir "nl-bench-noexe" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      let slept = ref [] in
      let exe = Filename.concat d "no-such-claude" in
      match (Bench_driver.claude ~exe ~sleep:(fun s -> slept := s :: !slept) ~timeout_s:10 ()).run (call "hi") with
      | Error m ->
          Run.contains m "claude";
          Run.eq ~show:floats !slept []
      | Ok _ -> failwith "expected Error from a missing exe"
      | exception e -> failwith ("raised " ^ Printexc.to_string e));
  Run.register "bench: driver: record and replay round-trip" (fun () ->
      let dir = Testlib.temp_dir "nl-bench-rec" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf dir) @@ fun () ->
      let tk : Bench_driver.tokens = { input = 1; cache_creation = 2; cache_read = 3; output = 4; cost_usd = Some 0.005 } in
      let scripted : Bench_driver.t =
        {
          name = "scripted";
          run =
            (fun c ->
              match c.iter with
              | 1 -> Ok { text = "one\n"; tokens = Some tk; duration_ms = Some 7 }
              | 2 -> Ok { text = "two"; tokens = None; duration_ms = None }
              | _ -> Error "boom");
        }
      in
      let rec_d = Bench_driver.recording ~dir scripted in
      let c i = call ~model:"m" ~iter:i "P" in
      let got = List.map (fun i -> rec_d.run (c i)) [ 1; 2; 3 ] in
      Run.eq ~show:(fun l -> String.concat " | " (List.map show_res l)) got (List.map (fun i -> scripted.run (c i)) [ 1; 2; 3 ]);
      let cell = Filename.concat dir "T01/m/nl" in
      let files = List.sort compare (Array.to_list (Sys.readdir cell)) in
      Run.eq ~show:str_list files [ "iter-1.reply"; "iter-1.usage.json"; "iter-2.reply"; "iter-3.error" ];
      let rp = Bench_driver.replay ~dir () in
      let e = Run.eq ~show:show_res in
      e (rp.run (c 1)) (Ok { text = "one\n"; tokens = Some tk; duration_ms = None });
      e (rp.run (c 2)) (Ok { text = "two"; tokens = None; duration_ms = None });
      e (rp.run (c 3)) (Error "boom");
      e (rp.run (c 4)) (Error ("replay: no " ^ Filename.concat cell "iter-4.reply"));
      write (Filename.concat cell "iter-2.error") "recorded failure";
      e (rp.run (c 2)) (Error "recorded failure");
      write (Filename.concat cell "iter-1.usage.json") "{";
      e (rp.run (c 1)) (Error ("replay: bad " ^ Filename.concat cell "iter-1.usage.json"));
      (* under --deterministic the paths are relative to the replay dir *)
      let rp = Bench_driver.replay ~rel:true ~dir () in
      e (rp.run (c 4)) (Error "replay: no T01/m/nl/iter-4.reply");
      e (rp.run (c 1)) (Error "replay: bad T01/m/nl/iter-1.usage.json"));
  Run.register "bench: driver: snippet is bounded and valid UTF-8" (fun () ->
      let euros = String.concat "" (List.init 10 (fun _ -> "\xe2\x82\xac")) in
      let e = Run.eq ~show:String.escaped in
      e (Bench_driver.snippet (String.make 199 'a' ^ euros)) (String.make 199 'a' ^ "\xe2\x80\xa6");
      e (Bench_driver.snippet (String.make 198 'a' ^ euros)) (String.make 198 'a' ^ "\xe2\x80\xa6");
      let s = Bench_driver.snippet (String.make 100 'a' ^ "\n" ^ euros ^ euros) in
      assert (not (String.contains s '\n'));
      assert (String.is_valid_utf_8 s);
      e (Bench_driver.snippet "a\r\nb") "a  b");
  Run.register "bench: driver: null and ref" (fun () ->
      let e = Run.eq ~show:show_res in
      e (Bench_driver.null.run (call "P")) (Ok { text = "```nl\n(val bench-null : int 0)\n```"; tokens = None; duration_ms = None });
      e
        (Bench_driver.null.run (call ~lang:Ocaml "P"))
        (Ok { text = "```ocaml\nlet bench_null : int = 0\n```"; tokens = None; duration_ms = None });
      let tasks_dir = Filename.concat (tree ()) "tasks" in
      let src = Run.read "nl/tests/unit/bench/tree/tasks/T01/ref.nl" in
      let r = (Bench_driver.ref_ ~tasks_dir).run (call "P") in
      e r (Ok { text = "```nl\n" ^ src ^ "```"; tokens = None; duration_ms = None });
      (match r with
      | Ok r -> Run.eq ~show:(function Ok s -> s | Error n -> string_of_int n) (Bench_prompt.extract r.text) (Ok src)
      | Error _ -> ());
      let ml = Run.read "nl/tests/unit/bench/tree/tasks/T01/ref.ml" in
      e ((Bench_driver.ref_ ~tasks_dir).run (call ~lang:Ocaml "P"))
        (Ok { text = "```ocaml\n" ^ ml ^ "```"; tokens = None; duration_ms = None }))

(* ---- the per-language checker and the hidden-test runs ---- *)

(* The tests below run with a temp cwd, where Run.repo_root cannot find the tree: the root is found once. *)
let root_once = lazy (Run.repo_root ())
let at_root p = Filename.concat (Lazy.force root_once) p
let read_root p = In_channel.with_open_bin (at_root p) In_channel.input_all
let nl_exe () = at_root "nl/_build/default/bin/main.exe"
let check_fixture n = read_root ("nl/tests/unit/bench/check/" ^ n)
let tree_ref_in id f = read_root (Printf.sprintf "nl/tests/unit/bench/invtree/tasks/%s/%s" id f)
let tree_ref id f = read_root (Printf.sprintf "nl/tests/unit/bench/tree/tasks/%s/%s" id f)

(* [f] runs with a fresh temp directory as the process cwd; the old cwd comes back after. *)
let in_tmp f =
  let d = Testlib.temp_dir "nl-bench-check" "" in
  let old = Sys.getcwd () in
  ignore (Lazy.force root_once);
  Fun.protect
    ~finally:(fun () -> Sys.chdir old; Bench_driver.rm_rf d)
    (fun () -> Sys.chdir d; f d)

let ends_with_line s l =
  let s = String.trim s in
  String.ends_with ~suffix:("\n" ^ l) s || s = l

let show_hidden (ok, txt) = Printf.sprintf "(%b, %S)" ok txt

let hidden ?build_timeout_s ?run_timeout_s t lang ~source =
  Bench_check.hidden ~nl_exe:(nl_exe ()) ?build_timeout_s ?run_timeout_s t lang ~source

(* fds 1 and 2 go to temp files around [f]; the two files' contents come back with [f]'s result *)
let with_fds f =
  flush stdout;
  flush stderr;
  let o = Testlib.temp_file "nl-fd1" "" and e = Testlib.temp_file "nl-fd2" "" in
  let s1 = Unix.dup ~cloexec:true Unix.stdout and s2 = Unix.dup ~cloexec:true Unix.stderr in
  let f1 = Unix.openfile o [ Unix.O_WRONLY; Unix.O_TRUNC ] 0 and f2 = Unix.openfile e [ Unix.O_WRONLY; Unix.O_TRUNC ] 0 in
  Unix.dup2 f1 Unix.stdout;
  Unix.dup2 f2 Unix.stderr;
  Unix.close f1;
  Unix.close f2;
  let rd p = In_channel.with_open_bin p In_channel.input_all in
  Fun.protect
    ~finally:(fun () ->
      flush stdout;
      flush stderr;
      Unix.dup2 s1 Unix.stdout;
      Unix.dup2 s2 Unix.stderr;
      Unix.close s1;
      Unix.close s2;
      Sys.remove o;
      Sys.remove e)
    (fun () ->
      let r = Fun.protect f ~finally:(fun () -> flush stdout; flush stderr) in
      flush stdout;
      flush stderr;
      (r, rd o, rd e))

let init_checker () =
  let t01 () = load_task (at_root "nl/tests/unit/bench/tree") "T01" and t14 () = load_task (at_root "nl/tests/unit/bench/tree") "T14" in
  Run.register "bench: check: nl clean and dirty" (fun () ->
      if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)"
      else
        in_tmp @@ fun _ ->
        let cli () =
          let code, out =
            Bench_proc.run ~timeout_s:120 (nl_exe ()) [ "check"; "--format"; "text"; "--deterministic"; "solution.nl" ]
          in
          ignore code;
          out
        in
        write "solution.nl" (tree_ref "T01" "ref.nl");
        let v = Bench_check.checker Nl in
        Run.eq ~show:string_of_bool v.clean true;
        Run.eq ~show:string_of_int v.exit 0;
        Run.eq ~show:String.escaped v.output "0 errors, 0 warnings\n";
        Run.eq ~show:String.escaped v.output (cli ());
        Run.eq ~show:str_list v.codes [];
        Run.eq ~show:string_of_bool (Bench_check.compiler_fault v) false;
        write "solution.nl" (check_fixture "bad.nl");
        let v = Bench_check.checker Nl in
        Run.eq ~show:string_of_bool v.clean false;
        Run.eq ~show:string_of_int v.exit 1;
        Run.eq ~show:str_list v.codes [ "type/mismatch" ];
        Run.contains v.output "solution.nl:";
        if has v.output (Filename.get_temp_dir_name ()) then failwith ("temp path in output: " ^ v.output);
        Run.eq ~show:String.escaped v.output (cli ());
        Run.eq ~show:string_of_bool (Bench_check.compiler_fault v) false;
        Run.eq ~show:string_of_bool (Bench_check.compiler_fault { v with exit = 3 }) true;
        Run.eq ~show:string_of_bool (Bench_check.compiler_fault { v with exit = 4 }) true);
  Run.register "bench: check: ocaml clean and dirty" (fun () ->
      in_tmp @@ fun _ ->
      write "solution.ml" (tree_ref "T01" "ref.ml");
      let v = Bench_check.checker Ocaml in
      Run.eq ~show:string_of_bool v.clean true;
      Run.eq ~show:string_of_int v.exit 0;
      write "solution.ml" "let x : int = \"s\"\n";
      let v = Bench_check.checker Ocaml in
      Run.eq ~show:string_of_bool v.clean false;
      Run.contains v.output "Error";
      Run.eq ~show:str_list v.codes []);
  Run.register "bench: hidden: ref passes, null fails" (fun () ->
      in_tmp @@ fun _ ->
      List.iter
        (fun (t : Bench_task.t) ->
          let ok lang f =
            let r = hidden t lang ~source:(tree_ref t.id f) in
            if not (fst r) then failwith (Printf.sprintf "%s %s ref: %s" t.id f (show_hidden r))
          in
          ok Nl "ref.nl";
          ok Ocaml "ref.ml";
          let bad lang =
            let src =
              match Bench_driver.null.run (call ~lang "P") with
              | Ok r -> (match Bench_prompt.extract r.text with Ok s -> s | Error _ -> failwith "null extract")
              | Error m -> failwith m
            in
            let r = hidden t lang ~source:src in
            if fst r then failwith (Printf.sprintf "%s null %s passed: %s" t.id (Bench_task.lang_name lang) (show_hidden r));
            r
          in
          let _, txt = bad Nl in
          Run.contains txt "\"ok\":false";
          let _, txt = bad Ocaml in
          Run.contains txt "Unbound value";
          if not (ends_with_line txt "exit 1") then failwith ("ocaml null: no exit line: " ^ txt))
        [ t01 (); t14 () ]);
  Run.register "bench: hidden: a run that never ends" (fun () ->
      in_tmp @@ fun _ ->
      let t = t01 () in
      let r = hidden t Ocaml ~source:(tree_ref "T01" "ref.ml") in
      if not (fst r) then failwith ("ref: " ^ show_hidden r);
      let t0 = Unix.gettimeofday () in
      let ok, txt = hidden ~run_timeout_s:5 t Ocaml ~source:(check_fixture "loop.ml") in
      let el = Unix.gettimeofday () -. t0 in
      Printf.printf "  (perf: loop.ml %.1f s)\n" el;
      Run.eq ~show:string_of_bool ok false;
      if not (ends_with_line txt "timeout") then failwith ("loop.ml: no timeout line: " ^ txt);
      if el < 5. then failwith (Printf.sprintf "loop.ml returned in %.1f s, before the 5 s timeout" el);
      if el >= 30. then failwith (Printf.sprintf "loop.ml took %.1f s" el);
      let t0 = Unix.gettimeofday () in
      let ok, txt = hidden ~build_timeout_s:20 t Nl ~source:(check_fixture "loop.nl") in
      let el = Unix.gettimeofday () -. t0 in
      Printf.printf "  (perf: loop.nl %.1f s)\n" el;
      Run.eq ~show:string_of_bool ok false;
      if not (ends_with_line txt "timeout") then failwith ("loop.nl: no timeout line: " ^ txt);
      if el >= 30. then failwith (Printf.sprintf "loop.nl took %.1f s" el));
  Run.register "bench: hidden: ocaml builds without -strict-sequence" (fun () ->
      in_tmp @@ fun _ ->
      let src = "let rec length l = List.rev l; match l with [] -> 0 | _ :: r -> 1 + length r\n" in
      write "solution.ml" src;
      let v = Bench_check.checker Ocaml in
      if not v.clean then failwith ("checker: " ^ v.output);
      let r = hidden (t01 ()) Ocaml ~source:src in
      if not (fst r) then failwith ("hidden: " ^ show_hidden r));
  Run.register "bench: hidden: ocaml exit 0 before the tests is not a pass" (fun () ->
      in_tmp @@ fun _ ->
      let ok, txt = hidden (t01 ()) Ocaml ~source:"let length _ = 42\nlet () = exit 0\n" in
      Run.eq ~show:string_of_bool ok false;
      if not (ends_with_line txt "tests 0 of 3") then failwith ("no tests line: " ^ txt);
      (* one passing check of three, then exit 0 *)
      let src = "let length l = if l = [] then 0 else if List.length l = 3 then 3 else exit 0\n" in
      let ok, txt = hidden (t01 ()) Ocaml ~source:src in
      Run.eq ~show:string_of_bool ok false;
      if not (ends_with_line txt "tests 2 of 3") then failwith ("no tests line: " ^ txt));
  Run.register "bench: hidden: top-level prints stay in hidden.txt" (fun () ->
      in_tmp @@ fun _ ->
      let (ok, txt), o, e = with_fds (fun () -> hidden (t01 ()) Ocaml ~source:(check_fixture "noisy.ml")) in
      Run.eq ~show:String.escaped o "";
      Run.eq ~show:String.escaped e "";
      if not ok then failwith ("noisy.ml: " ^ txt);
      Run.contains txt "x\n";
      Run.contains txt "boo\n";
      Run.contains txt "PASS hidden: length of three");
  Run.register "bench: hidden: given nli files are copied in" (fun () ->
      let d = Testlib.temp_dir "nl-bench-given" "" in
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      let tasks = Filename.concat d "tasks" in
      Sys.mkdir tasks 0o755;
      if Sys.command (Printf.sprintf "cp -r %s %s" (Filename.quote (at_root "nl/tests/unit/bench/tree/tasks/T01")) (Filename.quote tasks)) <> 0
      then failwith "cp T01";
      Sys.mkdir (Filename.concat (Filename.concat tasks "T01") "given") 0o755;
      write (Filename.concat d "tasks/T01/given/x.nli") (read_root "nl/tests/unit/bench/forms.nli");
      let t = load_task d "T01" in
      if t.nlis <> [ "given/x.nli" ] then failwith "x.nli not loaded";
      in_tmp @@ fun w ->
      let ok, txt = hidden t Nl ~source:(tree_ref "T01" "ref.nl") in
      if not (Sys.file_exists (Filename.concat w "hidden/x.nli")) then failwith "hidden/x.nli missing";
      if not ok then print_endline ("  (ref run with the extra nli: not ok: " ^ txt ^ ")"));
  Run.register "bench: hidden: a model test sharing the prefix does not count" (fun () ->
      in_tmp @@ fun _ ->
      let src = tree_ref "T01" "ref.nl" ^ "\n(test \"hidden: mine\" true)\n" in
      let ok, txt = hidden (t01 ()) Nl ~source:src in
      Run.contains txt "\"tests\":4";
      Run.contains txt "\"ok\":true";
      Run.eq ~show:string_of_bool ok false)

(* ---- nl bench-agent end to end, through the binary ---- *)

let bench_fixture p = at_root ("nl/tests/unit/bench/" ^ p)

let cp_r src dst =
  if Sys.command (Printf.sprintf "cp -r %s %s" (Filename.quote src) (Filename.quote dst)) <> 0 then failwith ("cp " ^ src)

(* A fresh temp dir holding tree/ (the unit tree) and replies/ (the recording). *)
let bench_tmp () =
  let d = Testlib.temp_dir "nl-bench-run" "" in
  at_exit (fun () -> Bench_driver.rm_rf d);
  cp_r (bench_fixture "tree") (Filename.concat d "tree");
  cp_r (bench_fixture "replies") (Filename.concat d "replies");
  d

(* nl bench-agent with [d] as its cwd, the common flags, then [args]: (exit, stdout, stderr). *)
let bench_agent ?(out = "tree") ?(format = "json") ?(date = "2026-01-01") ?(models = "m-small") ?(det = true) ?(pre = "") d args =
  let o = Testlib.temp_file "nl-bench-out" "" and e = Testlib.temp_file "nl-bench-err" "" in
  let argv =
    [ "bench-agent"; "--out"; out; "--date"; date ] @ (if det then [ "--deterministic" ] else []) @ [ "--format"; format; "--models"; models ] @ args
  in
  let cmd =
    Printf.sprintf "cd %s && %s%s %s > %s 2> %s" (Filename.quote d) pre (Filename.quote (nl_exe ()))
      (String.concat " " (List.map Filename.quote argv)) (Filename.quote o) (Filename.quote e)
  in
  let code = Sys.command cmd in
  let rd p = In_channel.with_open_bin p In_channel.input_all in
  let r = (code, rd o, rd e) in
  Sys.remove o;
  Sys.remove e;
  r

let ok_run (code, out, err) =
  if code <> 0 then failwith (Printf.sprintf "exit %d; stderr: %s; stdout: %s" code err out);
  out

let replay_args = [ "--driver"; "replay"; "--replay"; "replies"; "--iterations"; "2" ]
let first_replay = lazy (let d = bench_tmp () in (d, ok_run (bench_agent d replay_args)))
let cell_dir d model lang task = List.fold_left Filename.concat d [ "tree"; "2026-01-01"; model ^ "-" ^ lang; task ]
let ls p = List.sort compare (Array.to_list (Sys.readdir p))

(* Every file under [d], as (relative path, bytes), sorted. *)
let rec tree_bytes d rel =
  List.concat_map
    (fun n ->
      let r = if rel = "" then n else rel ^ "/" ^ n in
      let p = Filename.concat d r in
      if Sys.is_directory p then tree_bytes d r else [ (r, In_channel.with_open_bin p In_channel.input_all) ])
    (ls (if rel = "" then d else Filename.concat d rel))

let lines s = List.filter (fun l -> l <> "") (String.split_on_char '\n' s)
let z3_gated name f = Run.register name (fun () -> if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)" else f ())
let mtime p = (Unix.stat p).Unix.st_mtime

(* ---- --env-file, warning-tolerant parse_claude, base_url ---- *)

let show_ops ops =
  "["
  ^ String.concat ";" (List.map (function Bench_env.Set (k, v) -> Printf.sprintf "Set(%s,%s)" k v | Unset k -> "Unset " ^ k) ops)
  ^ "]"

let show_res_ops = function Ok o -> show_ops o | Error m -> "Error " ^ m

let rf_sentinel = "sk-SENTINEL-7f3a"

(* A fake claude on PATH: --version is fine; -p appends its model to [d]/calls, writes its environment to
   [d]/marks/<model>, prints two warning lines, then the result (the null nl reply, cost 0.5), then a stray line. *)
let fake_env_claude d =
  let bin = Filename.concat d "fakebin" in
  Bench_driver.mkdir_p bin;
  Bench_driver.mkdir_p (Filename.concat d "marks");
  write (Filename.concat d "reply.tpl")
    ({|{"type":"result","subtype":"success","is_error":false,"api_error_status":null,"result":"```nl\n(val bench-null : int 0)\n```","usage":{"input_tokens":10,"cache_creation_input_tokens":0,"cache_read_input_tokens":0,"output_tokens":5},"total_cost_usd":0.5,"modelUsage":{"@M@":{}}}|} ^ "\n");
  let exe = Filename.concat bin "claude" in
  let q = Filename.quote in
  write exe
    (Printf.sprintf
       "#!/bin/sh\n\
        [ \"$1\" = --version ] && { echo 9.9.9; exit 0; }\n\
        m=\"\"; while [ $# -gt 0 ]; do [ \"$1\" = --model ] && m=\"$2\"; shift; done\n\
        echo \"$m\" >> %s\n\
        env > %s/\"$m\"\n\
        echo 'connectors: 3 unreachable' >&2\n\
        echo '[claude-code:unrecognized_model] {\"model\":\"'\"$m\"'\"}' >&2\n\
        sed \"s/@M@/$m/\" %s\n\
        echo stray\n"
       (q (Filename.concat d "calls")) (q (Filename.concat d "marks")) (q (Filename.concat d "reply.tpl")));
  Unix.chmod exe 0o755;
  "env PATH=" ^ q bin ^ ":\"$PATH\" "

let init_env () =
  z3_gated "bench: page: fragments check and emit" (fun () ->
      let f = Filename.concat (Lazy.force root_once) "nl/tests/unit/bench/page-forms.nl" in
      let o = { (Driver.default_opts ()) with format = Json; deterministic = true; refine = true } in
      let ds, _, _ = Driver.check_files o [ f ] in
      Run.eq ~show:(fun l -> String.concat "," l) (List.map (fun (x : Diag.t) -> x.code) ds) [];
      Run.eq ~show:string_of_int (Driver.exit_code ds o) 0;
      let rc, out = Bench_proc.run ~timeout_s:120 (nl_exe ()) [ "emit"; "--deterministic"; f ] in
      if rc <> 0 then failwith (Printf.sprintf "nl emit rc %d: %s" rc out));
  Run.register "bench: env: parse" (fun () ->
      let e = Run.eq ~show:show_res_ops in
      let p = Bench_env.parse ~path:"f" in
      e (p "export K=V\nT=x=y\nunset K\n\n# c\r\nA=1\r\nB=\"v\"\n  C=3\n")
        (Ok [ Set ("K", "V"); Set ("T", "x=y"); Unset "K"; Set ("A", "1"); Set ("B", "\"v\""); Set ("C", "3") ]);
      e (p "") (Ok []);
      e (p "A=\n") (Ok [ Set ("A", "") ]);
      (* "exportK=V" is the ordinary assignment to a variable named exportK *)
      e (p "exportK=V") (Ok [ Set ("exportK", "V") ]);
      let bad = "f:%d: expected K=V, export K=V or unset K" in
      e (p "A=1\nexport V") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 2));
      e (p "=V") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 1));
      e (p "\n\nunset") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 3));
      e (p "unset a b") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 1));
      e (p "echo hi") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 1));
      e (p "1A=2") (Error (Printf.sprintf (Scanf.format_from_string bad "%d") 1));
      let a = Bench_env.apply [ Set ("A", "9"); Unset "B"; Set ("C", "3") ] [| "A=1"; "B=2" |] in
      Run.eq ~show:(fun a -> str_list (Array.to_list a)) a [| "A=9"; "C=3" |];
      Run.eq ~show:(fun a -> str_list (Array.to_list a)) (Bench_env.apply [ Set ("A", "9") ] [| "X=1"; "A=1"; "Y=2" |]) [| "X=1"; "A=9"; "Y=2" |];
      let b = Run.eq ~show:(function None -> "None" | Some s -> "Some " ^ s) in
      b (Bench_env.base_url [ Set ("ANTHROPIC_BASE_URL", "u") ]) (Some "u");
      b (Bench_env.base_url [ Set ("ANTHROPIC_BASE_URL", "u"); Unset "ANTHROPIC_BASE_URL" ]) None;
      b (Bench_env.base_url [ Set ("OTHER", "u") ]) None;
      (* export K=V keeps the value verbatim, like K=V; only a trailing CR goes *)
      e (p "export K=V \nK2=V \r\nexport K3=V\t\r\n") (Ok [ Set ("K", "V "); Set ("K2", "V "); Set ("K3", "V\t") ]));
  Run.register "bench: env: a base URL drops inherited Anthropic credentials" (fun () ->
      let parent = [| "ANTHROPIC_API_KEY=k"; "ANTHROPIC_AUTH_TOKEN=t"; "PATH=p" |] in
      let r ops = List.sort compare (Array.to_list (Bench_env.apply (Bench_env.guarded ops) parent)) in
      let e = Run.eq ~show:str_list in
      e (r [ Set ("ANTHROPIC_BASE_URL", "http://x") ]) [ "ANTHROPIC_BASE_URL=http://x"; "PATH=p" ];
      e (r [ Set ("ANTHROPIC_BASE_URL", "http://x"); Set ("ANTHROPIC_AUTH_TOKEN", "file") ])
        [ "ANTHROPIC_AUTH_TOKEN=file"; "ANTHROPIC_BASE_URL=http://x"; "PATH=p" ];
      e (r [ Set ("OTHER", "o") ]) [ "ANTHROPIC_API_KEY=k"; "ANTHROPIC_AUTH_TOKEN=t"; "OTHER=o"; "PATH=p" ]);
  Run.register "bench: driver: warnings before and after the result" (fun () ->
      let one = Run.read "nl/tests/unit/bench/probe.json" in
      let one = String.trim one in
      let reply = Str.global_replace (Str.regexp_string "model-a") "model-d" one in
      let noisy =
        "connectors: 3 unreachable\n[claude-code:unrecognized_model] {\"model\":\"model-d\"}\n" ^ reply ^ "\nstray\n"
      in
      let go s = Bench_driver.parse_claude ~model:"model-d" ~exit:0 s in
      Run.eq ~show:show_parse (go noisy) (go reply);
      (match go noisy with Ok _ -> () | r -> failwith (show_parse r));
      Run.eq ~show:show_parse (go ("  " ^ reply)) (go reply);
      (match go "warning only\n[x] {\"a\":1}\n" with
      | Error (Transient m) -> Run.contains m "unparseable output"
      | r -> failwith (show_parse r));
      (* a line that starts with { and is not JSON is the chosen line: later lines are not tried *)
      (match go ("{oops\n" ^ reply) with
      | Error (Transient m) -> Run.contains m "unparseable output"
      | r -> failwith (show_parse r)));
  z3_gated "bench: run: env-file usage errors" (fun () ->
      let d = bench_tmp () in
      write (Filename.concat d "ok.env") "ANTHROPIC_BASE_URL=http://example.invalid/x\n";
      write (Filename.concat d "bad.env") "ANTHROPIC_AUTH_TOKEN=whatever\nnot a line\n";
      let usage ?(models = "m-small") args msg =
        let code, out, err = bench_agent ~models d args in
        Run.eq ~show:string_of_int code 2;
        Run.eq ~show:Fun.id out "";
        Run.eq ~show:Fun.id err ("nl: " ^ msg ^ "\n")
      in
      let claude = [ "--driver"; "claude" ] in
      usage (claude @ [ "--env-file"; "m-small" ]) "--env-file: expected MODEL=PATH";
      usage (claude @ [ "--env-file"; "=ok.env" ]) "--env-file: expected MODEL=PATH";
      usage (claude @ [ "--env-file"; "m-small=" ]) "--env-file: expected MODEL=PATH";
      usage (claude @ [ "--env-file"; "m-big=ok.env" ]) "--env-file: m-big is not in --models";
      usage (claude @ [ "--env-file"; "m-small=ok.env"; "--env-file"; "m-small=ok.env" ]) "--env-file: duplicate model m-small";
      usage [ "--driver"; "null"; "--env-file"; "m-small=ok.env" ] "--env-file needs --driver claude";
      usage (claude @ [ "--env-file"; "m-small=nope.env" ]) "--env-file: cannot read nope.env";
      usage (claude @ [ "--env-file"; "m-small=bad.env" ]) "--env-file: bad.env:2: expected K=V, export K=V or unset K";
      if Sys.file_exists (Filename.concat d "tree/2026-01-01") then failwith "a usage error created the date dir");
  z3_gated "bench: run: env-file values never reach an artefact" (fun () ->
      let d = bench_tmp () in
      let pre = fake_env_claude d in
      let envf = Filename.concat d "m-other.env" in
      write envf
        (Printf.sprintf "# a comment\nexport ANTHROPIC_BASE_URL=http://example.invalid/anthropic\nANTHROPIC_AUTH_TOKEN=%s\n" rf_sentinel);
      let url = "http://example.invalid/anthropic" in
      let args =
        [ "--driver"; "claude"; "--env-file"; "m-other=" ^ envf; "--tasks"; "T01"; "--langs"; "nl"; "--iterations"; "1"; "--record"; "rec" ]
      in
      let pre = pre ^ "env ANTHROPIC_API_KEY=sk-PARENT-KEY " in
      let base = (fun ?(probe = []) () -> bench_agent ~models:"m-small,m-other" ~det:false ~pre d (args @ probe)) in
      let code, out, err = base () in
      if code <> 0 then failwith (Printf.sprintf "exit %d; stderr: %s; stdout: %s" code err out);
      let mark m = Filename.concat (Filename.concat d "marks") m in
      let has_var m = Str.string_match (Str.regexp ".*ANTHROPIC_\\(BASE_URL\\|AUTH_TOKEN\\)=") (String.concat "" (String.split_on_char '\n' (Bench_driver.read_file (mark m)))) 0 in
      Run.eq ~show:string_of_bool (has_var "m-other") true;
      Run.eq ~show:string_of_bool (has_var "m-small") false;
      Run.contains (Bench_driver.read_file (mark "m-other")) ("ANTHROPIC_AUTH_TOKEN=" ^ rf_sentinel);
      Run.contains (Bench_driver.read_file (mark "m-other")) ("ANTHROPIC_BASE_URL=" ^ url);
      (* the parent credential is dropped over the file's base URL, kept for the other model *)
      Run.eq ~show:string_of_bool (Str.string_match (Str.regexp ".*sk-PARENT-KEY") (String.concat "" (String.split_on_char '\n' (Bench_driver.read_file (mark "m-other")))) 0) false;
      Run.contains (Bench_driver.read_file (mark "m-small")) "sk-PARENT-KEY";
      let tree = Filename.concat d "tree" and rc = Filename.concat d "rec" in
      let files = tree_bytes tree "" @ tree_bytes rc "" in
      if files = [] then failwith "no artefacts";
      let leaks s = try ignore (Str.search_forward (Str.regexp_string "sk-SENTINEL") s 0); true with Not_found -> false in
      List.iter (fun (r, b) -> if leaks b || leaks r then failwith ("sentinel in " ^ r)) files;
      if leaks out || leaks err then failwith "sentinel in stdout or stderr";
      let cj m = Bench_driver.read_file (Filename.concat (cell_dir d m "nl" "T01") "run.json") in
      Run.contains (cj "m-other") ({|"base_url":"|} ^ url ^ {|"|});
      Run.contains (cj "m-other") {|"cost_usd":null|};
      Run.contains (cj "m-small") {|"base_url":null|};
      Run.contains (cj "m-small") {|"cost_usd":0.5|};
      Run.contains (Bench_driver.read_file (Filename.concat rc "T01/m-other/nl/iter-1.usage.json")) {|"cost_usd":null|};
      Run.contains (Bench_driver.read_file (Filename.concat rc "T01/m-small/nl/iter-1.usage.json")) {|"cost_usd":0.5|};
      let results = Bench_driver.read_file (Filename.concat tree "RESULTS-2026-01-01.md") in
      Run.contains results ("- Base URL: m-other \xe2\x86\x92 " ^ url);
      Run.contains results "- Total cost: $0.5000 (models over a base URL excluded: m-other)";
      Run.contains results "- Cost is not reported for a model run over a base URL";
      (* --probe: one line per model, no cost, no value *)
      let code, pout, perr = bench_agent ~models:"m-small,m-other" ~det:false ~pre d [ "--driver"; "claude"; "--env-file"; "m-other=" ^ envf; "--probe" ] in
      if code <> 0 then failwith (Printf.sprintf "probe exit %d; stderr: %s" code perr);
      Run.eq ~show:string_of_int (List.length (lines pout)) 2;
      if leaks pout || leaks perr then failwith "sentinel in probe output";
      (* the base_url is part of the resume key: without --env-file m-other is redone, m-small reloaded *)
      let count m = List.length (List.filter (( = ) m) (lines (Bench_driver.read_file (Filename.concat d "calls")))) in
      let small = count "m-small" and other = count "m-other" in
      ignore
        (ok_run (bench_agent ~models:"m-small,m-other" ~det:false ~pre d [ "--driver"; "claude"; "--tasks"; "T01"; "--langs"; "nl"; "--iterations"; "1" ]));
      Run.eq ~show:string_of_int (count "m-small") small;
      Run.eq ~show:string_of_int (count "m-other") (other + 1);
      Run.contains (cj "m-other") {|"base_url":null|};
      Run.contains (cj "m-other") {|"cost_usd":0.5|})

let init_end_to_end () =
  z3_gated "bench: run: replay is byte-pinned" (fun () ->
      let d, out = Lazy.force first_replay in
      Run.eq ~show:Fun.id out (read_root "nl/tests/unit/bench/expected/replay.ndjson");
      Run.eq ~show:Fun.id
        (Bench_driver.read_file (List.fold_left Filename.concat d [ "tree"; "RESULTS-2026-01-01.md" ]))
        (read_root "nl/tests/unit/bench/expected/RESULTS-2026-01-01.md");
      Run.eq ~show:Fun.id
        (Bench_driver.read_file (Filename.concat (cell_dir d "m-small" "nl" "T01") "run.json"))
        (read_root "nl/tests/unit/bench/expected/run-T01-nl.json");
      let pr = Bench_driver.read_file (Filename.concat (cell_dir d "m-small" "nl" "T01") "iter-1.prompt") in
      if not (String.starts_with ~prefix:"=== system prompt ===\nYou write complete source files." pr) then failwith "iter-1.prompt head";
      Run.contains pr "=== user prompt ===\nYou are writing one nl source file";
      let files m l t = str_list (ls (cell_dir d m l t)) in
      Run.eq ~show:Fun.id (files "m-small" "nl" "T01") (str_list [ "hidden.txt"; "iter-1.nl"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "run.json" ]);
      Run.eq ~show:Fun.id (files "m-small" "nl" "T14")
        (str_list [ "hidden.txt"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "iter-2.nl"; "iter-2.prompt"; "iter-2.reply"; "iter-2.txt"; "run.json" ]);
      let two = [ "hidden.txt"; "iter-1.ml"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "iter-2.ml"; "iter-2.prompt"; "iter-2.reply"; "iter-2.txt"; "run.json" ] in
      Run.eq ~show:Fun.id (files "m-small" "ocaml" "T01") (str_list two);
      Run.eq ~show:Fun.id (files "m-small" "ocaml" "T14") (str_list two);
      Run.eq ~show:str_list (ls (Filename.concat d "tree/2026-01-01")) [ "m-small-nl"; "m-small-ocaml" ];
      Run.eq ~show:Fun.id
        (Bench_driver.read_file (Filename.concat (cell_dir d "m-small" "nl" "T14") "iter-1.txt"))
        (Bench_prompt.no_block 0 ^ "\n"));
  z3_gated "bench: run: deterministic repeat and resume" (fun () ->
      let d1, out1 = Lazy.force first_replay in
      let d2 = bench_tmp () in
      let out2 = ok_run (bench_agent d2 replay_args) in
      Run.eq ~show:Fun.id out2 out1;
      let b1 = tree_bytes (Filename.concat d1 "tree") "" and b2 = tree_bytes (Filename.concat d2 "tree") "" in
      Run.eq ~show:str_list (List.map fst b2) (List.map fst b1);
      List.iter2 (fun (r, a) (_, b) -> if a <> b then failwith ("bytes differ: " ^ r)) b1 b2;
      (* resume: only T14 ocaml lost its run.json *)
      Sys.remove (Filename.concat (cell_dir d1 "m-small" "ocaml" "T14") "run.json");
      let kept = [ cell_dir d1 "m-small" "nl" "T01"; cell_dir d1 "m-small" "nl" "T14"; cell_dir d1 "m-small" "ocaml" "T01" ] in
      let stamps () = List.concat_map (fun c -> [ mtime c; mtime (Filename.concat c "run.json"); mtime (Filename.concat c "hidden.txt") ]) kept in
      let before = stamps () in
      let t14 = Filename.concat (cell_dir d1 "m-small" "ocaml" "T14") "iter-1.reply" in
      let t14_before = mtime t14 in
      Unix.sleepf 1.1;
      let out3 = ok_run (bench_agent d1 replay_args) in
      Run.eq ~show:Fun.id out3 out1;
      if stamps () <> before then failwith "a reloaded cell was touched";
      if mtime t14 = t14_before then failwith "T14 ocaml was not re-run";
      Run.eq ~show:Fun.id
        (Bench_driver.read_file (Filename.concat d1 "tree/RESULTS-2026-01-01.md"))
        (Bench_driver.read_file (Filename.concat d2 "tree/RESULTS-2026-01-01.md"));
      if not (Sys.file_exists (Filename.concat (cell_dir d1 "m-small" "ocaml" "T14") "run.json")) then failwith "no new run.json";
      List.iter2 (fun (r, a) (_, b) -> if a <> b then failwith ("bytes differ after resume: " ^ r)) b2 (tree_bytes (Filename.concat d1 "tree") ""));
  z3_gated "bench: run: a run.json without base_url reloads" (fun () ->
      let d = bench_tmp () in
      ignore (ok_run (bench_agent d replay_args));
      let c = cell_dir d "m-small" "nl" "T01" in
      let rj = Filename.concat c "run.json" in
      let j = Bench_driver.read_file rj in
      let j' = Str.global_replace (Str.regexp_string {|"base_url":null,|}) "" j in
      if j' = j then failwith "run.json has no base_url";
      write rj j';
      let before = mtime rj and before_c = mtime (Filename.concat c "iter-1.reply") in
      Unix.sleepf 1.1;
      ignore (ok_run (bench_agent d replay_args));
      if mtime rj <> before || mtime (Filename.concat c "iter-1.reply") <> before_c then failwith "a run.json without base_url was not reloaded");
  z3_gated "bench: run: a reloaded cell keeps its cache read" (fun () ->
      let d = bench_tmp () in
      ignore (ok_run (bench_agent d replay_args));
      let results () = Bench_driver.read_file (Filename.concat d "tree/RESULTS-2026-01-01.md") in
      let fresh = results () in
      Run.contains fresh "| m-small | nl | 1.5 | 2/2 | 2/2 | 3622 | 3622 | 2000 | 1822 |";
      let c = cell_dir d "m-small" "nl" "T01" in
      let before = mtime (Filename.concat c "run.json") in
      Unix.sleepf 1.1;
      ignore (ok_run (bench_agent d replay_args));
      if mtime (Filename.concat c "run.json") <> before then failwith "cell was not reloaded";
      Run.eq ~show:Fun.id (results ()) fresh;
      Run.contains (results ()) "| m-small | nl | 1.5 | 2/2 | 2/2 | 3622 | 3622 | 2000 | 1822 |");
  z3_gated "bench: run: a re-run clears an interrupted cell" (fun () ->
      let d = bench_tmp () in
      let c = cell_dir d "m-small" "ocaml" "T01" in
      Bench_driver.mkdir_p c;
      List.iter (fun n -> List.iter (fun x -> write (Filename.concat c (Printf.sprintf "iter-%d.%s" n x)) "stale\n") [ "reply"; "ml"; "txt" ]) [ 1; 2; 3 ];
      ignore (ok_run (bench_agent d replay_args));
      Run.eq ~show:Fun.id (str_list (ls c))
        (str_list [ "hidden.txt"; "iter-1.ml"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "iter-2.ml"; "iter-2.prompt"; "iter-2.reply"; "iter-2.txt"; "run.json" ]);
      if Bench_driver.read_file (Filename.concat c "iter-1.reply") = "stale\n" then failwith "iter-1.reply kept the stale bytes";
      (* a run.json from another driver is not reloaded: the cell is re-run and cleared *)
      let n = cell_dir d "m-small" "nl" "T01" in
      let rj = Filename.concat n "run.json" in
      let j = Bench_driver.read_file rj in
      let j' = Str.global_replace (Str.regexp_string {|"driver":"replay"|}) {|"driver":"null"|} j in
      if j' = j then failwith "run.json has no \"driver\":\"replay\"";
      write rj j';
      write (Filename.concat n "iter-9.txt") "stale\n";
      ignore (ok_run (bench_agent d replay_args));
      Run.eq ~show:Fun.id (str_list (ls n)) (str_list [ "hidden.txt"; "iter-1.nl"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "run.json" ]);
      Run.eq ~show:Fun.id (Bench_driver.read_file rj) (read_root "nl/tests/unit/bench/expected/run-T01-nl.json");
      (* a run.json from another iteration cap is not reloaded either *)
      write (Filename.concat n "iter-9.txt") "stale\n";
      ignore (ok_run (bench_agent d [ "--driver"; "replay"; "--replay"; "replies"; "--iterations"; "8"; "--tasks"; "T01"; "--langs"; "nl" ]));
      Run.eq ~show:Fun.id (str_list (ls n)) (str_list [ "hidden.txt"; "iter-1.nl"; "iter-1.prompt"; "iter-1.reply"; "iter-1.txt"; "run.json" ]);
      Run.contains (Bench_driver.read_file rj) {|"driver":"replay","iterations_cap":8,|});
  z3_gated "bench: run.json records warnings and contracts" (fun () ->
      let d = bench_tmp () in
      let args = [ "--driver"; "replay"; "--replay"; "replies"; "--iterations"; "2"; "--tasks"; "T01"; "--langs"; "nl" ] in
      ignore (ok_run (bench_agent d args));
      let rj = Filename.concat (cell_dir d "m-small" "nl" "T01") "run.json" in
      let j = Yojson.Safe.from_string (Bench_driver.read_file rj) in
      Run.eq ~show:Fun.id (Yojson.Safe.to_string (Yojson.Safe.Util.member "warnings" j)) "0";
      Run.eq ~show:Fun.id (Yojson.Safe.to_string (Yojson.Safe.Util.member "contracts" j)) {|{"fns":1,"contracted":0,"refined_types":0}|};
      (* absent fields read as 0 and do not change the resume key: the cell is reloaded, not re-run *)
      let stripped = match j with `Assoc l -> `Assoc (List.filter (fun (k, _) -> k <> "warnings" && k <> "contracts") l) | j -> j in
      write rj (Yojson.Safe.to_string stripped ^ "\n");
      let before = mtime rj in
      Unix.sleepf 1.1;
      ignore (ok_run (bench_agent d args));
      if mtime rj <> before then failwith "a run.json without warnings and contracts was not reloaded");
  z3_gated "bench: warnings from the summary line" (fun () ->
      let d = bench_tmp () in
      let todos = String.concat "\n" (List.init 25 (fun i -> Printf.sprintf "(fn w%d ((x : int)) : int (todo \"w%d\"))" i i)) in
      write (Filename.concat d "replies/T01/m-small/nl/iter-1.reply") ("```nl\n" ^ todos ^ "\n```\n");
      ignore (ok_run (bench_agent d [ "--driver"; "replay"; "--replay"; "replies"; "--iterations"; "2"; "--tasks"; "T01"; "--langs"; "nl" ]));
      let c = cell_dir d "m-small" "nl" "T01" in
      let j = Yojson.Safe.from_string (Bench_driver.read_file (Filename.concat c "run.json")) in
      Run.eq ~show:Fun.id (Yojson.Safe.to_string (Yojson.Safe.Util.member "warnings" j)) "25";
      (* the printed text is cut at the default 20; the count is not *)
      Run.contains (Bench_driver.read_file (Filename.concat c "iter-1.txt")) "0 errors, 25 warnings (5 suppressed)");
  Run.register "bench: run: a sticky interrupt stops the cell before any write" (fun () ->
      let d = bench_tmp () in
      let t = load_task (Filename.concat d "tree") "T01" in
      let cdir = cell_dir d "m-small" "nl" "T01" in
      let calls = ref 0 in
      (* the signal arrives while the driver's child runs; the child still returns a reply *)
      let driver : Bench_driver.t =
        { name = "null"; run = (fun c -> incr calls; Bench_proc.interrupted := true; Bench_driver.null.run c) }
      in
      let r : Bench.req =
        { models = [ "m-small" ]; tasks = None; langs = [ Nl ]; iterations = 2; call_timeout = 300; driver = Null; record = None; out = Filename.concat d "tree";
          date = None; format = Json; deterministic = true; probe = false; env_files = []; argv = [ "nl" ] }
      in
      let old = Sys.getcwd () in
      let raised =
        Fun.protect ~finally:(fun () -> Bench_proc.interrupted := false) @@ fun () ->
        match Bench.run_cell r ~driver ~page:"P\n" ~page_digest:"PD" ~cdir t ~model:"m-small" Nl with
        | _ -> false
        | exception Bench_proc.Interrupted -> true
      in
      if not raised then failwith "Interrupted did not propagate";
      Run.eq ~show:Fun.id (Sys.getcwd ()) old;
      Run.eq ~show:string_of_int !calls 1;
      Run.eq ~show:str_list (ls cdir) [];
      Run.eq ~show:string_of_bool !Bench_proc.interrupted false);
  z3_gated "bench: run: an oversized prompt is a driver error" (fun () ->
      let d = bench_tmp () in
      let md = List.fold_left Filename.concat d [ "tree"; "tasks"; "T01"; "task.md" ] in
      let pad = String.concat "" (List.init 1000 (fun _ -> String.make 99 'x' ^ "\n")) in
      write md (Bench_driver.read_file md ^ "\n" ^ pad);
      let out = ok_run (bench_agent d [ "--driver"; "null" ]) in
      let ls_ = lines out in
      let err l = Printf.sprintf {|{"task":"T01","model":"m-small","lang":"%s","iterations_to_green":null,"tokens":null,"hidden_tests_pass":null,"error":"driver: prompt exceeds 96 KiB"}|} l in
      Run.eq ~show:Fun.id (List.nth ls_ 0) (err "nl");
      Run.eq ~show:Fun.id (List.nth ls_ 1) (err "ocaml");
      Run.eq ~show:Fun.id (List.nth ls_ 4) {|{"bar":{"model":"m-small","nl_median":1,"ocaml_median":1,"met":true,"tasks":1}}|};
      Run.eq ~show:Fun.id (List.nth ls_ 6) {|{"summary":{"cells":4,"errors":2,"results":"tree/RESULTS-2026-01-01.md","ok":true}}|};
      List.iter
        (fun l -> Run.eq ~show:Fun.id (str_list (ls (cell_dir d "m-small" l "T01"))) (str_list [ "hidden.txt"; "iter-1.error"; "iter-1.prompt"; "run.json" ]))
        [ "nl"; "ocaml" ];
      Run.eq ~show:Fun.id (Bench_driver.read_file (Filename.concat (cell_dir d "m-small" "nl" "T01") "iter-1.error")) "prompt exceeds 96 KiB");
  z3_gated "bench: run: null and ref" (fun () ->
      let d = bench_tmp () in
      let cells out = List.filteri (fun i _ -> i < 4) (lines out) in
      let want ~hidden =
        List.concat_map
          (fun t ->
            List.map
              (fun l -> Printf.sprintf {|{"task":"%s","model":"m-small","lang":"%s","iterations_to_green":1,"tokens":null,"hidden_tests_pass":%b}|} t l hidden)
              [ "nl"; "ocaml" ])
          [ "T01"; "T14" ]
      in
      Run.eq ~show:str_list (cells (ok_run (bench_agent d [ "--driver"; "null" ]))) (want ~hidden:false);
      let d = bench_tmp () in
      let out = ok_run (bench_agent d [ "--driver"; "ref" ]) in
      Run.eq ~show:str_list (cells out) (want ~hidden:true);
      Run.eq ~show:string_of_int (List.length (lines out)) 7);
  Run.register "bench: run: serve does not know bench-agent" (fun () ->
      let r, _ = Serve.handle (Serve.create ~cache:false ()) {|{"jsonrpc":"2.0","id":1,"method":"bench-agent"}|} in
      let r = Option.value r ~default:"" in
      Run.contains r "-32601";
      Run.contains r "unknown method bench-agent");
  z3_gated "bench: run: text format" (fun () ->
      let d = bench_tmp () in
      let out = ok_run (bench_agent ~out:(Filename.concat d "tree") ~format:"text" d [ "--driver"; "ref" ]) in
      let want =
        [ "T01  m-small  nl     green@1  tokens -  hidden pass"; "T01  m-small  ocaml  green@1  tokens -  hidden pass";
          "T14  m-small  nl     green@1  tokens -  hidden pass"; "T14  m-small  ocaml  green@1  tokens -  hidden pass";
          "bar m-small: nl 1 ocaml 1 \xe2\x86\x92 met (2 tasks)"; "bar overall: nl 1 ocaml 1 \xe2\x86\x92 met (2 tasks)";
          "results: " ^ Filename.concat d "tree/RESULTS-2026-01-01.md" ]
      in
      Run.eq ~show:Fun.id out (String.concat "\n" want ^ "\n"));
  Run.register "bench: run: usage errors" (fun () ->
      let d = bench_tmp () in
      let usage ?date ?models args msg =
        let code, out, err = bench_agent ?date ?models d args in
        Run.eq ~show:string_of_int code 2;
        Run.eq ~show:Fun.id out "";
        Run.eq ~show:Fun.id err ("nl: " ^ msg ^ "\n")
      in
      usage [ "--driver"; "replay" ] "--driver replay needs --replay DIR";
      usage [ "--driver"; "null"; "--replay"; "replies" ] "--replay DIR needs --driver replay";
      usage [ "--driver"; "replay"; "--replay"; "replies"; "--record"; "r" ] "--record cannot be used with --driver replay";
      usage [ "--driver"; "null"; "--iterations"; "9" ] "--iterations: 9 is not in 1..8";
      (* --call-timeout is checked before preflight and any driver call *)
      List.iter
        (fun a -> usage [ "--driver"; "null"; a ] "--call-timeout needs a positive integer")
        [ "--call-timeout=0"; "--call-timeout=-5"; "--call-timeout=x"; "--call-timeout=1.5"; "--call-timeout=" ];
      usage ~date:"2026-1-01" [ "--driver"; "null" ] "--date: 2026-1-01 is not YYYY-MM-DD";
      usage [ "--driver"; "null"; "--probe" ] "--probe needs --driver claude";
      usage ~models:"m-small,m-small" [ "--driver"; "null" ] "--models: duplicate model m-small";
      usage ~models:"Big" [ "--driver"; "null" ] "--models: Big is not a model name ([a-z0-9.-]+)";
      usage [ "--driver"; "null"; "--tasks"; "T99" ] "--tasks: unknown task T99";
      Bench_driver.rm_rf (Filename.concat d "tree/tasks/T14/ref.ml");
      usage [ "--driver"; "ref" ] "tree/tasks/T14/ref.ml: no such file (--driver ref)";
      if Sys.file_exists (Filename.concat d "tree/2026-01-01") then failwith "a usage error created the date dir");
  (* a host whose opam switch holds nl_rt satisfies the probe
     without NL_RT_LIB/OCAMLPATH, so the test asserts whichever host it runs on; the name says which *)
  let switch_has_rt = Sys.command "env -u OCAMLPATH ocamlfind query nl_rt > /dev/null 2>&1" = 0 in
  Run.register
    ("bench: run: preflight needs nl_rt"
    ^ if switch_has_rt then " (nl_rt found in the switch: preflight satisfied; exit 0 asserted)" else "")
    (fun () ->
      (* a copy of the binary outside _build, with no NL_RT_LIB: Tools.dune_env cannot find nl_rt; on a host
         without nl_rt in the switch the preflight's ocamlfind query fails (exit 2), else the run proceeds (exit 0) *)
      let d = bench_tmp () in
      let bin = Filename.concat d "a/b" in
      Bench_driver.mkdir_p bin;
      let exe = Filename.concat bin "nl" in
      cp_r (nl_exe ()) exe;
      let e = Testlib.temp_file "nl-bench-err" "" in
      let cmd =
        Printf.sprintf "cd %s && env -u NL_RT_LIB -u OCAMLPATH %s bench-agent --out tree --date 2026-01-01 --deterministic --models m-small --driver null --langs nl > /dev/null 2> %s"
          (Filename.quote d) (Filename.quote exe) (Filename.quote e)
      in
      let code = Sys.command cmd in
      let err = In_channel.with_open_bin e In_channel.input_all in
      Sys.remove e;
      if switch_has_rt then Run.eq ~show:Fun.id (string_of_int code ^ "\n" ^ err) "0\n"
      else begin
        Run.eq ~show:string_of_int code 2;
        Run.eq ~show:Fun.id err
          "nl: ocamlfind query nl_rt failed: the nl hidden runs need the nl_rt library (run dune build @install, or set NL_RT_LIB to the lib dir holding nl_rt/)\n";
        if Sys.file_exists (Filename.concat d "tree/2026-01-01") then failwith "a usage error created the date dir"
      end)

(* refinement checking is skipped while type errors remain, so no refine/* entry appears for line 6 (fuel) *)
let init_retry () =
  z3_gated "bench: retry causes: exactly the expected diagnostics remain" (fun () ->
      let o = { (Driver.default_opts ()) with format = Json; deterministic = true; refine = true } in
      let f = Filename.concat (Run.repo_root ()) "nl/tests/unit/bench/retry-causes.nl" in
      let ds, _, _ = Driver.check_files o [ f ] in
      let view (d : Diag.t) = (d.primary.span.start.line, d.code, d.message, List.map (fun (x : Diag.fix) -> x.title) d.fixes) in
      let show l = String.concat " | " (List.map (fun (n, c, m, t) -> Printf.sprintf "%d %s %s [%s]" n c m (String.concat "; " t)) l) in
      Run.eq ~show
        (List.sort compare (List.map view ds))
        [ (2, "type/unbound", "unbound name len", [ "len is a measure, valid in predicates only; in code use List.length" ]);
          (7, "type/unbound", "unbound name string_of_int", [ "use Int.to_string" ]) ])

(* ---- the invariants track ---- *)

let invtree () = at_root "nl/tests/unit/bench/invtree"

let copy_invtree () =
  let d = Testlib.temp_dir "nl-bench-inv" "" in
  if Sys.command (Printf.sprintf "cp -r %s/. %s" (Filename.quote (invtree ())) (Filename.quote d)) <> 0 then failwith "cp";
  d

let init_inv () =
  let i01 () = load_task (invtree ()) "I01" in
  Run.register "bench: task: I ids and invariants tag" (fun () ->
      let t = i01 () in
      Run.eq ~show:str_list t.tags [ "invariants" ];
      Run.eq ~show:string_of_bool (Bench_task.invariants t) true;
      if t.hidden_proof_nl = None then failwith "hidden_proof_nl missing";
      let d = copy_invtree () in
      Sys.remove (Filename.concat d "tasks/I01/hidden-proof.nl");
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d))
        "tasks/I01: hidden-proof.nl is required for an invariants task";
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/hidden-proof.nl") "(val x : int 0)\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d))
        "tasks/T01: hidden-proof.nl is only for invariants tasks";
      (* a domain tag belongs to the invariants track *)
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/tags") "plain money\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d)) "tasks/T01: money needs the invariants tag";
      let t01 = load_task (tree ()) "T01" in
      if t01.hidden_proof_nl <> None then failwith "T01 has hidden_proof_nl";
      Run.eq ~show:string_of_bool (Bench_task.invariants t01) false);
  Run.register "bench: checker cmd per tag" (fun () ->
      Run.eq ~show:Fun.id (Bench_prompt.checker_cmd (i01 ()) Nl) "nl check --strict --format text solution.nl";
      Run.eq ~show:Fun.id (Bench_prompt.checker_cmd (i01 ()) Ocaml) "ocamlfind ocamlopt -c solution.ml";
      Run.eq ~show:Fun.id (Bench_prompt.checker_cmd (load_task (tree ()) "T01") Nl) "nl check --format text solution.nl");
  z3_gated "bench: hidden: proof step then tests" (fun () ->
      in_tmp @@ fun _ ->
      let t = i01 () in
      let ok, txt = hidden t Nl ~source:(tree_ref_in "I01" "ref.nl") in
      if not ok then failwith ("ref: " ^ show_hidden (ok, txt));
      Run.contains txt "\"errors\":0";
      Run.contains txt "\n=== hidden tests ===\n";
      Run.contains txt "\"ok\":true";
      (* the contract removed: the tests still pass, the proof client does not *)
      let stripped = "(fn half ((n : {x : int | (and (<= 0 x) (<= x 1000))})) : int (/ n 2))\n" in
      let ok, txt = hidden t Nl ~source:stripped in
      Run.eq ~show:string_of_bool ok false;
      Run.contains txt "refine/postcondition";
      Run.contains txt "=== hidden tests ===");
  z3_gated "bench: hidden: proof step timeout is a fail" (fun () ->
      let d = copy_invtree () in
      write (Filename.concat d "tasks/I01/hidden-proof.nl")
        "(fn client ((n : {x : int | (and (<= 0 x) (<= x 1000))})) : {r : int | (<= r 500)} (budget 1) (half n))\n";
      let t = load_task d "I01" in
      in_tmp @@ fun _ ->
      let ok, txt = hidden t Nl ~source:(tree_ref_in "I01" "ref.nl") in
      Run.eq ~show:string_of_bool ok false;
      Run.contains txt "refine/timeout");
  z3_gated "bench: strict checker shows lints and contracts" (fun () ->
      in_tmp @@ fun _ ->
      write "solution.nl" (tree_ref_in "I01" "ref.nl");
      let v = Bench_check.checker ~strict:true Nl in
      Run.eq ~show:string_of_bool v.clean true;
      Run.contains v.output "contracts:";
      write "solution.nl" "(fn f ((qty : int)) : int qty)\n";
      let v = Bench_check.checker ~strict:true Nl in
      Run.eq ~show:string_of_int v.warnings 1;
      let v = Bench_check.checker Nl in
      Run.eq ~show:string_of_int v.warnings 0);
  Run.register "bench: report: invariants section" (fun () ->
      let meta = { Bench_report.date = "2026-01-01"; commit = "c"; driver = "ref"; models = [ "m" ]; langs = [ Bench_task.Nl ]; iterations = 3;
                   task_count = 2; set_digest = "d"; nl_page_sha = "n"; ocaml_page_sha = "o"; command = "x"; base_urls = []; isolation = None;
                   wall_s = None; cost_usd = None; cost_excluded = []; out = "bench"; record = None; artefacts_note = None } in
      let cells =
        [ cell ~warnings:5 ~contracts:{ fns = 3; contracted = 2; refined_types = 0 } ~tags:[ "invariants" ] "I01" "m" Nl (Some 1);
          cell ~warnings:7 ~contracts:{ fns = 11; contracted = 1; refined_types = 0 } "T01" "m" Nl (Some 1) ] in
      let md = Bench_report.results_md meta cells [] in
      let section name =
        let i = ref (-1) in
        (try
           for k = 0 to String.length md - String.length name do
             if !i < 0 && String.sub md k (String.length name) = name then i := k
           done
         with _ -> ());
        if !i < 0 then failwith ("no section " ^ name);
        let rest = String.sub md !i (String.length md - !i) in
        let rec find k = if k + 4 > String.length rest then String.length rest else if String.sub rest k 4 = "\n## " then k else find (k + 1) in
        String.sub rest 0 (find 3)
      in
      let main = section "## By model and language" and inv = section "## Invariants track" in
      Run.contains inv "| m | nl | 1 | 1/1 | 1/1 | ";
      Run.contains inv "| 5 | 2/3 |";
      Run.contains main "| 7 | 1/11 |";
      if has main "2/3" then failwith "I cell in the main table";
      if has inv "1/11" then failwith "T cell in the invariants track";
      Run.contains md "- The 05 §5 bar is not applied to the invariants track.\n";
      let md2 = Bench_report.results_md meta [ List.nth cells 1 ] [] in
      if has md2 "Invariants track" || has md2 "05 §5 bar is not applied" then failwith "empty section printed");
  (* an I-only run prints no Bar and no main table, one line instead, and the
     Artefacts line names I<nn>; the plain RESULTS fixtures stay byte-identical (the replay test) *)
  z3_gated "bench: report: I-only run" (fun () ->
      let d = Testlib.temp_dir "nl-bench-ionly" "" in
      at_exit (fun () -> Bench_driver.rm_rf d);
      Bench_driver.mkdir_p (Filename.concat d "tree");
      cp_r (Filename.concat (invtree ()) "tasks") (Filename.concat d "tree/tasks");
      cp_r (bench_fixture "tree/pages") (Filename.concat d "tree/pages");
      ignore (ok_run (bench_agent d [ "--driver"; "ref"; "--tasks"; "I01"; "--langs"; "nl" ]));
      Run.eq ~show:Fun.id
        (Bench_driver.read_file (List.fold_left Filename.concat d [ "tree"; "RESULTS-2026-01-01.md" ]))
        (read_root "nl/tests/unit/bench/expected/RESULTS-inv-I01.md"));
  z3_gated "bench: plain hidden runs one child and has no section marker" (fun () ->
      in_tmp @@ fun _ ->
      let n = ref 0 in
      Bench_proc.on_child := (fun pid -> if pid > 0 then incr n);
      Fun.protect ~finally:(fun () -> Bench_proc.on_child := ignore) @@ fun () ->
      let ok, txt = hidden (load_task (at_root "nl/tests/unit/bench/tree") "T01") Nl ~source:(tree_ref "T01" "ref.nl") in
      Run.eq ~show:string_of_bool ok true;
      Run.eq ~show:string_of_int !n 1;
      if has txt "=== hidden tests ===" then failwith "plain hidden.txt has a section marker")

(* ---- the invariants tasks of the unit tree: refs and stripped refs ---- *)

let i_ids = [ "I01"; "I11" ]
let i_tasks () = List.map (load_task (invtree ())) i_ids

(* The negative strip: every (requires ...) and (invariant ...) form deleted, every (ensures ...)
   replaced by (ensures true) (the same contract as none; a lemma needs at least one), every
   refined type {x : T | p} replaced by its base T. Strings and comments are copied verbatim. *)
let strip_contracts src =
  let n = String.length src in
  let b = Buffer.create n in
  let is_delim c = String.contains " \t\n\r()[]{}" c in
  (* index just past the bracket matching the opener at [i], skipping strings and comments *)
  let rec close i depth =
    if i >= n then n
    else
      match src.[i] with
      | '"' -> close (skip_str (i + 1)) depth
      | ';' -> close (skip_line i) depth
      | '(' | '[' | '{' -> close (i + 1) (depth + 1)
      | ')' | ']' | '}' -> if depth = 1 then i + 1 else close (i + 1) (depth - 1)
      | _ -> close (i + 1) depth
  and skip_str i = if i >= n then n else if src.[i] = '\\' then skip_str (i + 2) else if src.[i] = '"' then i + 1 else skip_str (i + 1)
  and skip_line i = if i >= n || src.[i] = '\n' then i else skip_line (i + 1) in
  (* the position of the depth-0 '|' token inside the brace opened at [i] (ending before [stop]), if any *)
  let bar_in i stop =
    let rec go k depth =
      if k >= stop - 1 then None
      else
        match src.[k] with
        | '"' -> go (skip_str (k + 1)) depth
        | ';' -> go (skip_line k) depth
        | '(' | '[' | '{' -> go (k + 1) (depth + 1)
        | ')' | ']' | '}' -> go (k + 1) (depth - 1)
        | '|' when depth = 0 && is_delim src.[k - 1] && is_delim src.[k + 1] -> Some k
        | _ -> go (k + 1) depth
    in
    go (i + 1) 0
  in
  let head_is i w =
    let m = String.length w in
    i + 1 + m < n && String.sub src (i + 1) m = w && is_delim src.[i + 1 + m]
  in
  let rec go i stop =
    if i < stop then
      match src.[i] with
      | '"' ->
          let j = skip_str (i + 1) in
          Buffer.add_string b (String.sub src i (j - i));
          go j stop
      | ';' ->
          let j = skip_line i in
          Buffer.add_string b (String.sub src i (j - i));
          go j stop
      | '(' when List.exists (head_is i) [ "requires"; "invariant" ] -> go (close i 0) stop
      | '(' when head_is i "ensures" ->
          Buffer.add_string b "(ensures true)";
          go (close i 0) stop
      | '{' -> (
          let j = close i 0 in
          match bar_in i j with
          | Some k ->
              (* {x : T | p}: keep T *)
              let colon = String.index_from src i ':' in
              go (colon + 1) k;
              go j stop
          | None ->
              Buffer.add_char b '{';
              go (i + 1) stop)
      | c ->
          Buffer.add_char b c;
          go (i + 1) stop
  in
  go 0 n;
  Buffer.contents b

(* the index of [cut] in [txt], or the length of [txt] when it is absent *)
let find_marker txt =
  let cut = "=== hidden tests ===" in
  let rec find k = if k + String.length cut > String.length txt then String.length txt else if String.sub txt k (String.length cut) = cut then k else find (k + 1) in
  find 0

(* The step (1) part of a hidden.txt: the error diagnostics as (code, line). *)
let proof_errors txt =
  let part = String.sub txt 0 (find_marker txt) in
  List.filter_map
    (fun l ->
      match Yojson.Safe.from_string l with
      | exception Yojson.Json_error _ -> None
      | j -> (
          let open Yojson.Safe.Util in
          match (member "severity" j, member "code" j) with
          | `String "error", `String c -> Some (c, (match member "line" (member "span" j) with `Int n -> n | _ -> 0))
          | _ -> None
          | exception Type_error _ -> None))
    (String.split_on_char '\n' part)

let init_inv_refs () =
  z3_gated "bench: tasks: the I11 ref passes strict and hidden, every fn contracted" (fun () ->
      let d = Testlib.temp_dir "nl-bench-i" "" in
      at_exit (fun () -> Bench_driver.rm_rf d);
      Bench_driver.mkdir_p (Filename.concat d "tree/tasks");
      cp_r (at_root "nl/tests/unit/bench/tree/pages") (Filename.concat d "tree/pages");
      List.iter (fun id -> cp_r (Filename.concat (invtree ()) ("tasks/" ^ id)) (Filename.concat d ("tree/tasks/" ^ id))) [ "I11" ];
      let out = ok_run (bench_agent d [ "--driver"; "ref"; "--tasks"; "I11" ]) in
      let cells = List.filteri (fun i _ -> i < 2) (lines out) in
      let want =
        List.concat_map
          (fun t ->
            List.map
              (fun l -> Printf.sprintf {|{"task":"%s","model":"m-small","lang":"%s","iterations_to_green":1,"tokens":null,"hidden_tests_pass":true}|} t l)
              [ "nl"; "ocaml" ])
          [ "I11" ]
      in
      Run.eq ~show:str_list cells want;
      List.iter
        (fun id ->
          let j = Yojson.Safe.from_file (Filename.concat (cell_dir d "m-small" "nl" id) "run.json") in
          let open Yojson.Safe.Util in
          let int k o = to_int (member k o) in
          let c = member "contracts" j in
          Run.eq ~show:(fun k -> id ^ " warnings " ^ string_of_int k) (int "warnings" j) 0;
          if int "fns" c < 1 then failwith (id ^ ": no fns");
          Run.eq ~show:(fun k -> id ^ " contracted " ^ string_of_int k) (int "contracted" c) (int "fns" c))
        [ "I11" ]);
  z3_gated "bench: tasks: negative proof clients" (fun () ->
      Run.eq ~show:str_list (List.map (fun (t : Bench_task.t) -> t.id) (i_tasks ())) i_ids;
      List.iter
        (fun (t : Bench_task.t) ->
          let stripped = strip_contracts (tree_ref_in t.id "ref.nl") in
          let src_lines = List.length (String.split_on_char '\n' stripped) in
          in_tmp @@ fun _ ->
          let ok, txt = hidden t Nl ~source:stripped in
          if ok then failwith (t.id ^ ": the stripped ref still passes");
          let errs = proof_errors txt in
          (match List.find_opt (fun (c, _) -> not (String.starts_with ~prefix:"refine/" c)) errs with
          | Some (c, l) -> failwith (Printf.sprintf "%s: the stripped ref fails with %s at line %d, not a proof" t.id c l)
          | None -> ());
          let in_clients = List.filter (fun (_, l) -> l > src_lines) errs in
          if in_clients = [] then failwith (t.id ^ ": no proof client fails on the stripped ref: " ^ show_hidden (ok, txt));
          (* step (2) still passes: the stripped ref behaves the same, only its proofs are gone *)
          let k = find_marker txt in
          if k = String.length txt then failwith (t.id ^ ": hidden.txt has no `=== hidden tests ===` line");
          let tests_part = String.sub txt k (String.length txt - k) in
          if not (has tests_part "\"ok\":true") then failwith (t.id ^ ": the stripped ref fails its hidden tests: " ^ tests_part);
          Printf.printf "  (%s: %d errors, %d in the clients: %s)\n" t.id (List.length errs) (List.length in_clients)
            (String.concat ", " (List.sort_uniq compare (List.map fst in_clients))))
        (i_tasks ()))

(* ---- --call-timeout; the collection-invariant task I11 ---- *)

let init_call_timeout () =
  Run.register "bench: call-timeout: default 300, a positive integer, else usage" (fun () ->
      Run.eq ~show:string_of_int Bench.default_call_timeout 300;
      Run.eq ~show:string_of_int (Bench.call_timeout_arg "600") 600;
      Run.eq ~show:string_of_int (Bench.call_timeout_arg "300") 300;
      Run.eq ~show:string_of_int (Bench.call_timeout_arg "1") 1;
      List.iter
        (fun s -> Run.eq ~show:Fun.id (usage_msg (fun () -> Bench.call_timeout_arg s)) "--call-timeout needs a positive integer")
        [ "0"; "-5"; "x"; ""; "+5"; "1.5"; "0x10"; "1_000"; " 5" ]);
  Run.register "bench: call-timeout: in the request JSON" (fun () ->
      let r : Bench.req =
        { models = [ "m" ]; tasks = None; langs = [ Nl ]; iterations = 1; call_timeout = 600; driver = Null; record = None; out = "o";
          date = None; format = Json; deterministic = true; probe = false; env_files = []; argv = [ "nl" ] }
      in
      Run.contains (Yojson.Safe.to_string (Dispatch.canonical (Dispatch.Bench_agent r))) {|"iterations":1,"call_timeout":600,|});
  Run.register "bench: task: collections needs the invariants tag" (fun () ->
      let d = copy_tree () in
      write (Filename.concat d "tasks/T01/tags") "plain collections\n";
      Run.eq ~show:Fun.id (usage_msg (fun () -> Bench_task.load_all d)) "tasks/T01: collections needs the invariants tag";
      let t = load_task (invtree ()) "I11" in
      Run.eq ~show:str_list t.tags [ "invariants"; "collections"; "orders" ]);
  (* the fixture invariants task with a lemma: both hidden steps pass on its ref; without the lemma call the solution
     itself does not prove report_total, and without report_total's ensures a proof client fails *)
  z3_gated "bench: hidden: I11 proof step then tests" (fun () ->
      let t = load_task (invtree ()) "I11" in
      let src = tree_ref_in "I11" "ref.nl" in
      in_tmp @@ fun _ ->
      let ok, txt = hidden t Nl ~source:src in
      if not ok then failwith ("ref: " ^ show_hidden (ok, txt));
      Run.contains txt "\"errors\":0";
      Run.contains txt "\n=== hidden tests ===\n";
      Run.contains txt "\"ok\":true";
      let replace a b s = Str.global_replace (Str.regexp_string a) b s in
      let no_lemma = replace "(do (total_eq (. o lines)) (order_total (. o lines)))" "(order_total (. o lines))" src in
      if no_lemma = src then failwith "the lemma call is not in the ref";
      let ok, txt = hidden t Nl ~source:no_lemma in
      Run.eq ~show:string_of_bool ok false;
      Run.contains txt "refine/postcondition";
      let weak =
        replace "{r : int | (and (= r (sum ((x : line)) (. o lines) (line_total_m x))) (<= 0 r))}" "int" no_lemma
      in
      if weak = no_lemma then failwith "report_total's refinement is not in the ref";
      let ok, txt = hidden t Nl ~source:weak in
      Run.eq ~show:string_of_bool ok false;
      Run.contains txt "hidden_proof_total_is_sum";
      Run.contains txt "\"ok\":true");
  z3_gated "bench: run: I11 through the ref driver, both languages" (fun () ->
      let d = Testlib.temp_dir "nl-bench-i11" "" in
      at_exit (fun () -> Bench_driver.rm_rf d);
      Bench_driver.mkdir_p (Filename.concat d "tree/tasks");
      cp_r (at_root "nl/tests/unit/bench/tree/pages") (Filename.concat d "tree/pages");
      cp_r (Filename.concat (invtree ()) "tasks/I11") (Filename.concat d "tree/tasks/I11");
      let out = ok_run (bench_agent d [ "--driver"; "ref"; "--tasks"; "I11" ]) in
      Run.eq ~show:str_list
        (List.filteri (fun i _ -> i < 2) (lines out))
        (List.map
           (fun l -> Printf.sprintf {|{"task":"I11","model":"m-small","lang":"%s","iterations_to_green":1,"tokens":null,"hidden_tests_pass":true}|} l)
           [ "nl"; "ocaml" ]));
  Run.register "bench: tasks: I11 uses quantifiers and lemmas" (fun () ->
      let src = tree_ref_in "I11" "ref.nl" in
      List.iter
        (fun f -> if not (has src f) then failwith ("I11: ref.nl has no " ^ f))
        [ "(forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))"; "(lemma total_eq"; "(sum ((x : line))"; "(total_eq (. o lines))" ];
      if not (has (tree_ref_in "I11" "task.md") "## Given (nl)") then failwith "I11: no Given")

let init () = init_env (); init_page (); init_tree_prompt (); init_hidden_count (); init_report (); init_drivers (); init_checker (); init_end_to_end (); init_retry (); init_inv (); init_inv_refs (); init_call_timeout ()
