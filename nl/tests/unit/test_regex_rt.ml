(* the runtime nl_rt.regex over re 1.14, in process. The domain test spawns domains, so this module
   registers after Test_rt (every Unix.fork of the run) and Test_rt_eio in all.ml *)

module R = Nl_rt_regex

let s_opt = function None -> "None" | Some s -> Printf.sprintf "Some %S" s
let s_list l = "[" ^ String.concat "; " (List.map (Printf.sprintf "%S") l) ^ "]"
let s_pair (a, b) = Printf.sprintf "(%d, %d)" a b
let yes b = Run.eq ~show:string_of_bool b true
let no b = Run.eq ~show:string_of_bool b false
let find_exn r s = match R.find_opt r s with Some m -> m | None -> failwith ("no match in " ^ s)
let pair = R.of_text "(\\d+)-(\\d+)"
let word = R.of_text "\\w+"
let upper m = String.uppercase_ascii (R.matched m)
let sep = R.of_text "[ ,]+"

let init () =
  Run.register "regex-rt: ^a+$ matches aaa" (fun () -> yes (R.matches (R.of_text "^a+$") "aaa"));
  Run.register "regex-rt: ^a+$ does not match ab" (fun () -> no (R.matches (R.of_text "^a+$") "ab"));
  Run.register "regex-rt: Caseless matches ABC against abc" (fun () -> yes (R.matches (R.of_text_with [ R.Caseless ] "abc") "ABC"));
  Run.register "regex-rt: without Caseless abc does not match ABC" (fun () -> no (R.matches (R.of_text "abc") "ABC"));
  Run.register "regex-rt: without Multiline ^b does not match a\\nb" (fun () -> no (R.matches (R.of_text "^b") "a\nb"));
  Run.register "regex-rt: with Multiline ^b matches a\\nb" (fun () -> yes (R.matches (R.of_text_with [ R.Multiline ] "^b") "a\nb"));
  Run.register "regex-rt: find_opt returns the leftmost match" (fun () ->
    Run.eq ~show:Fun.id (R.matched (find_exn (R.of_text "\\d+") "ab 12 cd 345")) "12");
  Run.register "regex-rt: find_opt of no match is None" (fun () -> Run.eq (R.find_opt (R.of_text "z") "abc" = None) true);
  Run.register "regex-rt: matched of (\\d+)-(\\d+) over x 12-34 y is 12-34" (fun () ->
    Run.eq ~show:Fun.id (R.matched (find_exn pair "x 12-34 y")) "12-34");
  Run.register "regex-rt: group_opt 1 is Some 12" (fun () -> Run.eq ~show:s_opt (R.group_opt (find_exn pair "x 12-34 y") 1) (Some "12"));
  Run.register "regex-rt: group_opt 2 is Some 34" (fun () -> Run.eq ~show:s_opt (R.group_opt (find_exn pair "x 12-34 y") 2) (Some "34"));
  Run.register "regex-rt: group_opt 3 is None" (fun () -> Run.eq ~show:s_opt (R.group_opt (find_exn pair "x 12-34 y") 3) None);
  Run.register "regex-rt: group_opt 0 equals matched" (fun () ->
    let m = find_exn pair "x 12-34 y" in
    Run.eq ~show:s_opt (R.group_opt m 0) (Some (R.matched m)));
  Run.register "regex-rt: an unmatched optional group is None" (fun () ->
    Run.eq ~show:s_opt (R.group_opt (find_exn (R.of_text "(a)?b") "b") 1) None);
  Run.register "regex-rt: an empty matched group is Some \"\"" (fun () ->
    Run.eq ~show:s_opt (R.group_opt (find_exn (R.of_text "(a*)b") "b") 1) (Some ""));
  Run.register "regex-rt: span of the pair match is (2, 7)" (fun () -> Run.eq ~show:s_pair (R.span (find_exn pair "x 12-34 y")) (2, 7));
  Run.register "regex-rt: find_all \\d on a1b22 has 3 matches" (fun () ->
    Run.eq ~show:string_of_int (List.length (R.find_all (R.of_text "\\d") "a1b22")) 3);
  Run.register "regex-rt: find_all x* on ab has 3 matches" (fun () ->
    Run.eq ~show:string_of_int (List.length (R.find_all (R.of_text "x*") "ab")) 3);
  Run.register "regex-rt: find_all a* on baa has 2 matches (empty match after a non-empty one skipped)" (fun () ->
    Run.eq ~show:s_list (List.map R.matched (R.find_all (R.of_text "a*") "baa")) [ ""; "aa" ]);
  Run.register "regex-rt: replace with uppercase over ab cd is AB CD" (fun () -> Run.eq ~show:Fun.id (R.replace word upper "ab cd") "AB CD");
  Run.register "regex-rt: replace_first changes only the first match" (fun () ->
    Run.eq ~show:Fun.id (R.replace_first word upper "ab cd") "AB cd");
  Run.register "regex-rt: replace_text inserts \\1 literally" (fun () ->
    Run.eq ~show:Fun.id (R.replace_text (R.of_text "(b)") "\\1" "abc") "a\\1c");
  Run.register "regex-rt: split [ ,]+ on \" a, b \" drops edge pieces" (fun () -> Run.eq ~show:s_list (R.split sep " a, b ") [ "a"; "b" ]);
  Run.register "regex-rt: split , on a,,b keeps the empty middle piece" (fun () ->
    Run.eq ~show:s_list (R.split (R.of_text ",") "a,,b") [ "a"; ""; "b" ]);
  Run.register "regex-rt: an empty-matching pattern: split x* on ab, replace_text x* on ab" (fun () ->
    Run.eq ~show:s_list (R.split (R.of_text "x*") "ab") [ "a"; "b" ];
    Run.eq ~show:Fun.id (R.replace_text (R.of_text "x*") "-" "ab") "-a-b-");
  Run.register "regex-rt: split_full [ ,]+ on \" a, b \" has 5 pieces, delimiters kept" (fun () ->
    let show = function R.Text s -> "T" ^ s | R.Delim m -> "D" ^ R.matched m in
    Run.eq ~show:s_list (List.map show (R.split_full sep " a, b ")) [ "D "; "Ta"; "D, "; "Tb"; "D " ]);
  Run.register "regex-rt: lit a.c does not match abc" (fun () -> no (R.matches (R.lit "a.c") "abc"));
  Run.register "regex-rt: lit a.c matches a.c" (fun () -> yes (R.matches (R.lit "a.c") "xa.cx"));
  (let tag = R.seq [ R.lit "<"; R.alt [ R.lit "p"; R.lit "div" ]; R.anything; R.lit ">" ] in
   Run.register "regex-rt: seq/alt/anything matches <div class=x>" (fun () -> yes (R.matches tag "<div class=x>"));
   Run.register "regex-rt: seq/alt/anything does not match <span>" (fun () -> no (R.matches tag "<span>")));
  Run.register "regex-rt: anything crosses a newline" (fun () ->
    yes (R.matches (R.seq [ R.lit "a"; R.anything; R.lit "b" ]) "a\n\nb"));
  Run.register "regex-rt: group via combinators over k=2 is Some 2" (fun () ->
    let r = R.seq [ R.lit "k="; R.group (R.alt [ R.lit "1"; R.lit "2" ]) ] in
    Run.eq ~show:s_opt (R.group_opt (find_exn r "k=2") 1) (Some "2"));
  Run.register "regex-rt: ^.$ does not match the two bytes of é" (fun () -> no (R.matches (R.of_text "^.$") "\xc3\xa9"));
  Run.register "regex-rt: ^..$ matches the two bytes of é" (fun () -> yes (R.matches (R.of_text "^..$") "\xc3\xa9"));
  Run.register "regex-rt: of_text ( aborts with the pattern" (fun () ->
    Run.eq ~show:Fun.id (Testlib.abort_of (fun () -> R.of_text "(")) "Regex.of-text: pattern refused at run time: (");
  Run.register "regex-rt: of_text \\1 aborts with the pattern" (fun () ->
    Run.eq ~show:Fun.id (Testlib.abort_of (fun () -> R.of_text "\\1")) "Regex.of-text: pattern refused at run time: \\1");
  Run.register "regex-rt: of_text_with flags aborts on a bad pattern too" (fun () ->
    Run.eq ~show:Fun.id (Testlib.abort_of (fun () -> R.of_text_with [ R.Caseless ] "[a")) "Regex.of-text: pattern refused at run time: [a");
  Run.register "regex-rt: group_opt at -1 is None" (fun () -> Run.eq ~show:s_opt (R.group_opt (find_exn pair "x 12-34 y") (-1)) None);
  Run.register "regex-rt: group_opt at nb_groups is None" (fun () ->
    let m = find_exn pair "x 12-34 y" in
    Run.eq ~show:string_of_int (Re.Group.nb_groups m) 3;
    Run.eq ~show:s_opt (R.group_opt m (Re.Group.nb_groups m)) None);
  Run.register "regex-rt: group_opt at max_int is None" (fun () -> Run.eq ~show:s_opt (R.group_opt (find_exn pair "x 12-34 y") max_int) None);
  Run.register "regex-rt: seq [] matches the empty string" (fun () ->
    yes (R.matches (R.seq []) "");
    Run.eq ~show:s_pair (R.span (find_exn (R.seq []) "abc")) (0, 0));
  Run.register "regex-rt: alt [] matches nothing" (fun () ->
    no (R.matches (R.alt []) "");
    no (R.matches (R.alt []) "abc"));
  Run.register "regex-rt: span has 0 <= start <= stop over 20 random inputs" (fun () ->
    let st = Random.State.make [| 3 |] in
    let r = R.of_text "b*a+|c" in
    for _ = 1 to 20 do
      let s = String.init (Random.State.int st 40) (fun _ -> "abc".[Random.State.int st 3]) in
      List.iter
        (fun m ->
          let a, b = R.span m in
          if not (0 <= a && a <= b && b <= String.length s) then failwith (Printf.sprintf "span (%d, %d) on %S" a b s))
        (R.find_all r s)
    done);
  (* the flag and byte-class statements of 03 §4.14 *)
  Run.register "regex-rt: Ungreedy swaps greedy and lazy quantifiers" (fun () ->
    let first r = R.matched (find_exn r "aaa") in
    Run.eq ~show:Fun.id (first (R.of_text "a+")) "aaa";
    Run.eq ~show:Fun.id (first (R.of_text "a+?")) "a";
    Run.eq ~show:Fun.id (first (R.of_text_with [ R.Ungreedy ] "a+")) "a";
    Run.eq ~show:Fun.id (first (R.of_text_with [ R.Ungreedy ] "a+?")) "aaa");
  Run.register "regex-rt: . excludes a newline, Dotall includes it" (fun () ->
    no (R.matches (R.of_text "^.$") "\n");
    yes (R.matches (R.of_text_with [ R.Dotall ] "^.$") "\n"));
  Run.register "regex-rt: $ is the end of the string without Multiline, a line end with it" (fun () ->
    no (R.matches (R.of_text "a$") "a\n");
    yes (R.matches (R.of_text "a$") "a");
    yes (R.matches (R.of_text_with [ R.Multiline ] "a$") "a\nb"));
  Run.register "regex-rt: \\w reads a byte as a Latin-1 letter" (fun () ->
    let w = R.of_text "^\\w$" in
    List.iter (fun c -> yes (R.matches w (String.make 1 (Char.chr c)))) [ 0xC0; 0xD6; 0xD8; 0xDF; 0xE0; 0xFF; 0xAA; 0xB5; 0xBA ];
    List.iter (fun c -> no (R.matches w (String.make 1 (Char.chr c)))) [ 0xD7; 0xF7; 0xA9; 0xBF ]);
  Run.register "regex-rt: Caseless folds 0xC0-0xDE with 0xE0-0xFE only" (fun () ->
    let folds a b = R.matches (R.of_text_with [ R.Caseless ] (Printf.sprintf "^%c$" (Char.chr a))) (String.make 1 (Char.chr b)) in
    List.iter (fun (a, b) -> yes (folds a b); yes (folds b a)) [ (0xC0, 0xE0); (0xD6, 0xF6); (0xD8, 0xF8); (0xDE, 0xFE) ];
    List.iter (fun (a, b) -> no (folds a b); no (folds b a)) [ (0xD7, 0xF7); (0xDF, 0xFF); (0xBF, 0xDF); (0xAA, 0x8A) ]);
  (* the three stated semantics of 03 §4.14 *)
  Run.register "regex-rt: \\Q\\E, () and a{0} compile and match the empty string" (fun () ->
    List.iter (fun p -> yes (R.matches (R.of_text p) "")) [ "\\Q\\E"; "()"; "a{0}" ]);
  Run.register "regex-rt: re 1.14 parses \\x{41} as the byte 0x14, not A" (fun () ->
    let r = Re.Perl.compile_pat "^\\x{41}$" in
    yes (Re.execp r "\x14");
    no (Re.execp r "A"));
  Run.register "regex-rt: Caseless does not fold UTF-8 E-acute (C3 89) and e-acute (C3 A9)" (fun () ->
    no (R.matches (R.of_text_with [ R.Caseless ] "^\xc3\x89$") "\xc3\xa9");
    no (R.matches (R.of_text_with [ R.Caseless ] "^\xc3\xa9$") "\xc3\x89"));
  Run.register "regex-rt: (a|aa)*b is linear: 1 MiB under 10 s, 2 MiB at most 3x the 1 MiB time + 50 ms" (fun () ->
    let r = R.of_text "(a|aa)*b" in
    let time n =
      let s = String.make n 'a' in
      let t0 = Unix.gettimeofday () in
      no (R.matches r s);
      Unix.gettimeofday () -. t0
    in
    let t1 = time 1_048_576 in
    let t2 = time 2_097_152 in
    Printf.printf "regex-rt timing: 1 MiB %.3f s, 2 MiB %.3f s\n%!" t1 t2;
    if t1 >= 10. then failwith (Printf.sprintf "1 MiB took %.3f s" t1);
    if t2 > (3. *. t1) +. 0.05 then failwith (Printf.sprintf "2 MiB took %.3f s, 1 MiB %.3f s" t2 t1));
  Run.register "regex-rt: one compiled value matched from 4 domains agrees" (fun () ->
    let last_fork = "rt: Quota spend is atomic across domains" in
    let rt_selected = match Sys.getenv_opt "NL_TEST_ONLY" with Some p when p <> "" -> String.starts_with ~prefix:p last_fork | _ -> true in
    if rt_selected && not !Testlib.forks_done then failwith "test_rt fork tests must run before any Domain.spawn";
    let r = R.of_text "[a-z]+(\\d*)" in
    let input = String.concat " " (List.init 200 (fun i -> Printf.sprintf "w%d x%d yy" i (i * 7))) in
    let run () = List.map (fun m -> (R.matched m, R.group_opt m 1)) (R.find_all r input) in
    let work () =
      let first = run () in
      for _ = 2 to 1000 do if run () <> first then failwith "a domain saw a different result" done;
      first
    in
    let ds = List.init 4 (fun _ -> Domain.spawn work) in
    let results = List.map Domain.join ds in
    let expected = run () in
    Run.eq ~show:string_of_int (List.length expected) 600;
    List.iter (fun got -> Run.eq (got = expected) true) results)
