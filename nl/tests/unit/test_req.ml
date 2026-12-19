(* Req.text and its gates, checked on Nl_rt.Req directly (the shims),
   plus the type-level contract through Testlib. *)

let some s = Some s
let show_opt = function None -> "None" | Some s -> "Some " ^ String.escaped s
let accepts f s = Run.eq ~show:show_opt (f s) (Some s)
let rejects name f s = Run.eq ~show:show_opt (f s) None; ignore name

let init () =
  Run.register "req: segment? rule" (fun () ->
    let f = Nl_rt.Req.segment_opt in
    List.iter (accepts f) [ "www.example.com"; "example.com:8080"; "a b"; "a"; "a.b"; "x%2e" ];
    List.iter (rejects "" f) [ ""; ".bad"; "www.example.com/.git"; ".."; "."; "a/b"; "a\\b"; "a\000b"; "a\nb"; "a\r"; "a\127"; "\t" ]);
  Run.register "req: path? rule" (fun () ->
    let f = Nl_rt.Req.path_opt in
    List.iter (accepts f) [ ""; "/"; "/a/b"; "/.git"; "/.well-known/x"; "//x"; "/a//b"; "/a%20b"; "/a b"; "/a/.b/c" ];
    List.iter (rejects "" f) [ "/../etc/passwd"; "a"; "/a/.."; "/.."; "../x"; "/a\000"; "/a\r\nb"; "/a\\b"; "/a\127"; "/a\n" ]);
  Run.register "req: header-value?" (fun () ->
    let f = Nl_rt.Req.header_value_opt in
    List.iter (accepts f) [ ""; "a b"; "x%0d"; "a\tb"; "\t"; "text/html; charset=utf-8" ];
    List.iter (rejects "" f) [ "a\rb"; "a\nb"; "a\000b"; "a\127"; "\001"; "x\r\ny: z" ]);
  Run.register "req: to-int?" (fun () ->
    let f = Nl_rt.Req.to_int_opt in
    Run.eq (f "-12") (Some (-12));
    Run.eq (f "0") (Some 0);
    Run.eq (f "9007199254740993") (Some 9007199254740993);
    List.iter (fun s -> Run.eq ~show:(function None -> "None" | Some n -> string_of_int n) (f s) None)
      [ "0x10"; "1_0"; "+1"; "1.0"; ""; "nan"; "-"; "--1"; " 1"; "1 "; "99999999999999999999"; "0b1"; "0o7" ]);
  Run.register "req: to-bool?" (fun () ->
    let f = Nl_rt.Req.to_bool_opt in
    Run.eq (f "true") (Some true);
    Run.eq (f "false") (Some false);
    List.iter (fun s -> Run.eq (f s) None) [ "True"; "1"; ""; "yes"; "true " ]);
  Run.register "req: one-of?" (fun () ->
    let a = String.make 1 'a' ^ "b" and b = "cd" in
    let l = [ a; b ] in
    (match Nl_rt.Req.one_of_opt (String.make 1 'c' ^ "d") l with
     | Some s -> if s != b then failwith "not the list's own element"
     | None -> failwith "no match");
    (match Nl_rt.Req.one_of_opt "ab" l with Some s -> if s != a then failwith "not physical" | None -> failwith "no match");
    Run.eq ~show:show_opt (Nl_rt.Req.one_of_opt "x" l) None;
    Run.eq ~show:show_opt (Nl_rt.Req.one_of_opt "AB" l) None;
    Run.eq ~show:show_opt (Nl_rt.Req.one_of_opt "ab" []) None);
  Run.register "req: slug?" (fun () ->
    let f = Nl_rt.Req.slug_opt in
    List.iter (accepts f) [ "a-1"; "a"; "-"; "0"; String.make 128 'a' ];
    List.iter (rejects "" f) [ "A"; ""; String.make 129 'a'; "a_b"; "a b"; "a/b"; "é" ]);
  Run.register "req: ops" (fun () ->
    let open Nl_rt.Req in
    Run.eq (length "abc") 3;
    Run.eq (equal "a" "a") true;
    Run.eq (equal "a" "b") false;
    Run.eq (starts_with "/api/x" "/api") true;
    Run.eq (starts_with "/ap" "/api") false;
    Run.eq (ends_with "a.css" ".css") true;
    Run.eq (ends_with "a.css" ".js") false;
    Run.eq (contains "hello world" "o w") true;
    Run.eq (contains "hello" "world") false;
    Run.eq (contains "abc" "") true;
    Run.eq (contains "" "a") false;
    Run.eq (contains_char "abc" 'b') true;
    Run.eq (contains_char "abc" 'z') false;
    Run.eq (index_opt "abcb" 'b') (Some 1);
    Run.eq (rindex_opt "abcb" 'b') (Some 3);
    Run.eq (index_opt "abc" 'z') None;
    Run.eq (sub_opt "hello" 1 3) (Some "ell");
    Run.eq (sub_opt "hello" 5 0) (Some "");
    Run.eq (sub_opt "hello" 3 3) None;
    Run.eq (sub_opt "hello" (-1) 1) None;
    Run.eq (sub_opt "hello" 0 (-1)) None;
    Run.eq (split '/' "/a//b") [ ""; "a"; ""; "b" ];
    Run.eq (split '/' "") [ "" ];
    Run.eq (trim "  a b \n") "a b";
    Run.eq (lowercase "AbC") "abc";
    Run.eq (uppercase "AbC") "ABC";
    Run.eq (append "a" "b") "ab";
    Run.eq (of_string "x") "x";
    Run.eq (unchecked "x") "x";
    Run.eq (equal_text "a" "a") true;
    Run.eq (compare_text "a" "b" < 0) true;
    Run.eq (hash_fold_text 0 "a" = Nl_rt.Hash.fold_string 0 "a") true);
  Run.register "req: types" (fun () ->
    let codes = Testlib.codes in
    Run.eq ~show:(String.concat ",") (codes "(fn f ((t : Req.text)) : int (String.length t))") [ "type/mismatch" ];
    Run.eq ~show:(String.concat ",") (codes "(fn f ((t : Req.text)) : int (Req.length t))") [];
    Run.eq ~show:(String.concat ",")
      (codes "(fn f ((t : Req.text)) : int (match (Req.segment? t) ((Some s) (String.length s)) (None 0)))") [];
    Run.eq ~show:(String.concat ",") (codes "(fn f ((s : string)) : Req.text s)") [ "type/mismatch" ];
    Run.eq ~show:(String.concat ",") (codes "(fn f ((s : string)) : Req.text (Req.of-string s))") [];
    Run.eq ~show:(String.concat ",") (codes "(fn f ((t : Req.text)) : string (Req.unchecked t))") [];
    Run.eq ~show:(String.concat ",") (codes "(fn f ((t : Req.text)) : string (^ \"a\" t))") [ "type/mismatch" ];
    Run.eq ~show:(String.concat ",")
      (codes "(type r (record (t : Req.text)) (derive eq compare hash))\n(fn same ((a : r) (b : r)) : bool (equal-r a b))") [])
