(* Html.t, Url.t, Secret.t on Nl_rt directly, and their types through Testlib. *)

let show_opt = function None -> "None" | Some s -> "Some " ^ String.escaped s

let init () =
  Run.register "html: text escapes" (fun () ->
    Run.eq ~show:Fun.id (Nl_rt.Html.text "& < > \" '") "&amp; &lt; &gt; &quot; &#39;";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "plain") "plain";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "") "";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "&amp;") "&amp;amp;";
    Run.eq ~show:Fun.id (Nl_rt.Html.of_req "<b>") "&lt;b&gt;";
    Run.eq ~show:Fun.id (Nl_rt.Html.concat [ "a"; Nl_rt.Html.text "<"; "b" ]) "a&lt;b";
    Run.eq ~show:Fun.id Nl_rt.Html.empty "");
  (* `/` and every control byte are entity-encoded too, so `Html.to-string (Html.of-req t)`
     holds no `/`, CR, LF or NUL and is inert in a path or header sink *)
  Run.register "html: slash and control bytes" (fun () ->
    Run.eq ~show:Fun.id (Nl_rt.Html.text "a/b") "a&#47;b";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "x\r\nSet-Cookie: a=b") "x&#13;&#10;Set-Cookie: a=b";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "\000\t\x1f\x7f") "&#0;&#9;&#31;&#127;";
    Run.eq ~show:Fun.id (Nl_rt.Html.text "caf\xc3\xa9 ~") "caf\xc3\xa9 ~";
    let out = Nl_rt.Html.to_string (Nl_rt.Html.of_req "../../etc/passwd\r\n\000") in
    String.iter (fun c -> if c = '/' || Char.code c < 0x20 || Char.code c = 0x7f then failwith ("unescaped byte in " ^ out)) out);
  Run.register "html: raw is identity" (fun () ->
    let s = "<b>" ^ "x" in
    if Nl_rt.Html.raw s != s then failwith "raw copied";
    if Nl_rt.Html.to_string s != s then failwith "to_string copied";
    if Nl_rt.Req.of_string s != s || Nl_rt.Req.unchecked s != s || Nl_rt.Secret.reveal s != s then failwith "identity");
  Run.register "html: hooks" (fun () ->
    Run.eq (Nl_rt.Html.equal_t "a" "a") true;
    Run.eq (Nl_rt.Html.compare_t "a" "b" < 0) true;
    Run.eq (Nl_rt.Html.hash_fold_t 3 "a" = Nl_rt.Hash.fold_string 3 "a") true;
    Run.eq ~show:Fun.id (Format.asprintf "%a" Nl_rt.Html.pp_t "a") "\"a\"");
  Run.register "url: of-string? table" (fun () ->
    let f = Nl_rt.Url.of_string_opt in
    List.iter (fun s -> Run.eq ~show:show_opt (f s) (Some s))
      [ "https://a.b/c?d=e"; "http://h/"; "/path"; "/"; "http://h"; "/a?b=c&d=e#f" ];
    List.iter (fun s -> Run.eq ~show:show_opt (f s) None)
      [ "javascript:alert(1)"; "//evil"; "ftp://x"; "/a b"; "https://h/\r\n"; ""; "data:x"; "http://"; "https://"; "https:///x";
        "/\\evil.example"; "https://h/\\x"; "/a\"b"; "/a<b"; "/a>b"; "/a\127"; "/a\000"; "relative"; "HTTP://h/" ];
    Run.eq ~show:show_opt (Nl_rt.Url.of_req_opt "/x") (Some "/x");
    Run.eq ~show:show_opt (Nl_rt.Url.of_req_opt "//x") None);
  Run.register "url: with-param encodes" (fun () ->
    let u = Option.get (Nl_rt.Url.of_string_opt "/p") in
    let u1 = Nl_rt.Url.with_param u "n" "Smith & Sons" in
    Run.eq ~show:Fun.id u1 "/p?n=Smith%20%26%20Sons";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param u1 "k" "v") "/p?n=Smith%20%26%20Sons&k=v";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param u "a b" "A-z0_9.~") "/p?a%20b=A-z0_9.~";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param u "k" "\xc3\xa9\000") "/p?k=%C3%A9%00";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param "/p#top" "k" "v") "/p?k=v#top";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param "/p?a=1#f?x" "k" "v") "/p?a=1&k=v#f?x";
    Run.eq ~show:Fun.id (Nl_rt.Url.with_param "/p#a?b" "k" "v") "/p?k=v#a?b";
    Run.eq ~show:Fun.id (Nl_rt.Url.to_string u) "/p");
  Run.register "url: hooks" (fun () ->
    Run.eq (Nl_rt.Url.equal_t "/a" "/a") true;
    Run.eq (Nl_rt.Url.compare_t "/a" "/b" < 0) true;
    Run.eq (Nl_rt.Url.hash_fold_t 3 "/a" = Nl_rt.Hash.fold_string 3 "/a") true);
  Run.register "secret: equal? constant-time shape" (fun () ->
    let e = Nl_rt.Secret.equal in
    Run.eq (e "abc" "abc") true;
    Run.eq (e "" "") true;
    Run.eq (e "abc" "abd") false;
    Run.eq (e "abc" "ab") false;
    Run.eq (e "ab" "abc") false;
    Run.eq (e "" "a") false;
    Run.eq (e "a\000" "a") false;
    Run.eq (Nl_rt.Secret.length "abc") 3);
  Run.register "secret: of-env?" (fun () ->
    let name = Printf.sprintf "NL_PROV_TEST_%d" (Unix.getpid ()) in
    Run.eq ~show:show_opt (Nl_rt.Secret.of_env_opt name) None;
    Unix.putenv name "s3cret";
    Run.eq ~show:show_opt (Nl_rt.Secret.of_env_opt name) (Some "s3cret"));
  Run.register "types: typecheck" (fun () ->
    let codes = Testlib.codes in
    let sc = String.concat "," in
    Run.eq ~show:sc (codes "(fn f ((t : Req.text)) : int (String.length t))") [ "type/mismatch" ];
    Run.eq ~show:sc
      (codes "(fn f ((t : Req.text)) : int (match (Req.segment? t) ((Some s) (String.length s)) (None 0)))") [];
    Run.eq ~show:sc (codes "(fn f ((a : Secret.t) (b : Secret.t)) : bool (= a b))") [ "type/not-comparable" ];
    Run.eq ~show:sc (codes "(fn f ((a : Secret.t) (b : Secret.t)) : bool (Secret.equal? a b))") [];
    Run.eq ~show:sc (codes "(fn f ((s : string)) : string (Secret.reveal (Secret.of-string s)))") [];
    Run.eq ~show:sc (codes "(fn f ((s : string)) : int (Secret.length s))") [ "type/mismatch" ];
    Run.eq ~show:sc (codes "(fn f ((s : string)) : Html.t (Html.text s))") [];
    Run.eq ~show:sc (codes "(fn f ((s : string)) : Html.t s)") [ "type/mismatch" ];
    Run.eq ~show:sc (codes "(fn f ((t : Req.text)) : Html.t (Html.of-req t))") [];
    Run.eq ~show:sc (codes "(fn f ((h : Html.t)) : string h)") [ "type/mismatch" ];
    Run.eq ~show:sc (codes "(fn f ((u : Url.t) (v : Url.t)) : bool (= u v))") [];
    Run.eq ~show:sc (codes "(fn f ((u : Url.t)) : string u)") [ "type/mismatch" ];
    Run.eq ~show:sc (codes "(fn f ((u : Url.t)) : string (Url.to-string u))") [])
