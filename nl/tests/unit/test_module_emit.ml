(* module-mode emission, [nl emit --module FILE --into DIR] (11 §5, §7). Each test
   copies a fixture of tests/unit/emit/module/ to [m.nl] in a fresh temporary directory and runs the
   built nl there; the module is written to [<dir>/into] unless a test says otherwise. *)

let exe () = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe"
let fixture f = Run.read ("nl/tests/unit/emit/module/" ^ f ^ ".nl")
let write path s = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc s)
let read path = In_channel.with_open_bin path In_channel.input_all
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)
let show_list l = "[" ^ String.concat "; " l ^ "]"

(* a fresh directory holding [m.nl] (the fixture's text) and an empty [into/] *)
let setup src =
  let d = Testlib.temp_dir "nl-module" "" in
  write (Filename.concat d "m.nl") src;
  Sys.mkdir (Filename.concat d "into") 0o755;
  d

(* [nl emit args] from [cwd]: exit code, stdout, stderr *)
let nl ~cwd args =
  let out = Testlib.temp_file "nl-module" ".out" and err = Testlib.temp_file "nl-module" ".err" in
  let cmd = Filename.quote_command (exe ()) ("emit" :: "--no-refine" :: "--deterministic" :: args) ~stdout:out ~stderr:err in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote cwd) cmd) in
  let o = read out and e = read err in
  Sys.remove out;
  Sys.remove err;
  (code, o, e)

let emit_module ?(extra = []) d = nl ~cwd:d ([ "--module"; "m.nl"; "--into"; "into" ] @ extra)
let into d = Filename.concat d "into"
let ls dir = let a = Sys.readdir dir in Array.sort compare a; Array.to_list a
let ml d = read (Filename.concat (into d) "m.ml")

(* the JSON lines of an output: diagnostics, the result object, the summary *)
let json_lines out =
  List.filter_map (fun l -> if String.trim l = "" then None else Some (Yojson.Safe.from_string l)) (String.split_on_char '\n' out)

let field k = function `Assoc l -> List.assoc_opt k l | _ -> None
let str_field k j = match field k j with Some (`String s) -> s | _ -> failwith ("no string field " ^ k)
let diags out = List.filter (fun j -> field "code" j <> None) (json_lines out)
let codes out = List.map (str_field "code") (diags out)
let result out = match List.find_opt (fun j -> field "module" j <> None) (json_lines out) with Some j -> j | None -> failwith ("no result in:\n" ^ out)
let strings = function Some (`List l) -> List.map (function `String s -> s | _ -> failwith "not a string") l | _ -> failwith "not a list"

let the_diag code out =
  match List.filter (fun j -> str_field "code" j = code) (diags out) with
  | d :: _ -> d
  | [] -> failwith (Printf.sprintf "no %s in:\n%s" code out)

(* [ocamlfind ocamlc -package pkgs -c file] in [dir] succeeds *)
let ocamlfind_ok ?(flags = []) ~pkgs dir file =
  let log = Filename.concat dir (file ^ ".log") in
  let cmd = Filename.quote_command "ocamlfind" ([ "ocamlc"; "-package"; pkgs ] @ flags @ [ "-c"; file ]) ~stdout:log ~stderr:log in
  Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) cmd) = 0

let init () =
  (* an imported .nli type's (shim ..), an applied OCaml type
     expression, spells the type in the .mli and the .ml *)
  Run.register "module: type_shim of an imported .nli type spells the type" (fun () ->
    let d = setup (fixture "type_shim") in
    write (Filename.concat d "proc.nli") (Run.read "nl/tests/unit/emit/module/proc.nli");
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    let flat s = Str.global_replace (Str.regexp "[ \n]+") " " s in
    let mli = flat (read (Filename.concat (into d) "m.mli")) in
    let shim = "Eio_unix.Process.mgr_ty Eio.Resource.t" in
    Run.contains mli (Printf.sprintf "val keep : %s -> %s" shim shim);
    Run.contains (flat (ml d)) (Printf.sprintf "let keep (m : %s) : %s =" shim shim);
    lacks mli "Proc.mgr";
    lacks (ml d) "Proc.mgr";
    if not (ocamlfind_ok ~pkgs:"eio,eio.unix" (into d) "m.mli") then
      failwith ("ocamlfind ocamlc -c m.mli failed:\n" ^ read (Filename.concat (into d) "m.mli.log")));

  (* the pure half's sqltype and query record inline in module mode (no nl_rt.sql), are
     spelled by their Nl_rt.Sql names (Mssql.query and the errors too), and the inlined module compiles with no package *)
  Run.register "module: Sql.sqltype and the query record inline" (fun () ->
    let d =
      setup
        "(fn widths ((u : unit)) : (list (tuple string Sql.sqltype)) [(tuple \"a\" (Sql.Int Sql.I8)) (tuple \"b\" (Sql.Float Sql.F4)) (tuple \"c\" (Sql.Decimal 19 2)) (tuple \"d\" (Sql.Nvarchar None)) (tuple \"e\" Sql.Date) (tuple \"f\" (Sql.Unsupported \"xml\"))])\n(fn wire ((u : unit)) : string (Sql.text-of (Sql.read-query \"select 1\" Sql.no-params Sql.no-rows)))\n(fn keep ((q : (Mssql.query unit unit Sql.read))) : (Mssql.query unit unit Sql.read) q)\n(fn err ((x : Sql.error) (y : (Sql.write-error int))) : string (match x ((Sql.Connection m) m) ((Sql.Query c _) c) ((Sql.Decode _) (match y ((Sql.Failed _) \"f\") (_ \"w\")))))\n"
    in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (ls (into d)) [ "m.ml" ];
    Run.contains (ml d) "let widths (u : unit) : (string * Nl_rt.Sql.sqltype) list =";
    Run.contains (ml d) "let keep (q : (unit, unit, unit) Nl_rt.Sql.query)";
    Run.contains (ml d) "Nl_rt.Sql.Int Nl_rt.Sql.I8";
    (* the errors are the pure half's too *)
    Run.contains (ml d) "(x : Nl_rt.Sql.error)";
    Run.contains (ml d) "Nl_rt.Sql.Connection";
    Run.contains (ml d) "type sqltype =";
    Run.contains (ml d) "dialect : [ `Pg | `Mssql ];";
    lacks (ml d) "Nl_rt_sql";
    if not (ocamlfind_ok ~pkgs:"stdlib" (into d) "m.ml") then failwith ("ocamlfind ocamlc -c m.ml failed:\n" ^ read (Filename.concat (into d) "m.ml.log")));

  Run.register "module: writes exactly the .ml and .mli" (fun () ->
    let d = setup (fixture "sig") in
    let code, _, err = emit_module d in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:Fun.id err "";
    Run.eq ~show:show_list (ls (into d)) [ "m.ml"; "m.mli" ];
    let d = setup (fixture "pure") in
    let code, _, _ = emit_module d in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:show_list (ls (into d)) [ "m.ml" ];
    (* nothing beside the .nl either *)
    Run.eq ~show:show_list (ls d) [ "into"; "m.nl" ]);

  Run.register "module: usage errors" (fun () ->
    let d = setup (fixture "pure") in
    let usage args msg =
      let code, out, err = nl ~cwd:d args in
      Run.eq ~show:string_of_int code 2;
      Run.eq ~show:Fun.id out "";
      Run.eq ~show:Fun.id err ("nl: " ^ msg ^ "\n")
    in
    usage [ "--module"; "m.nl"; "--out"; "o" ] "`--module` writes files beside existing OCaml; use `--out` for a project";
    usage [ "--module"; "m.nl" ] "--module needs --into DIR";
    usage [ "--into"; "into"; "m.nl" ] "--into needs --module";
    usage [ "--allow-runtime"; "m.nl" ] "--allow-runtime needs --module";
    usage [ "--module"; "m.nl"; "--into"; "nope" ] "--into nope: no such directory";
    Run.eq ~show:show_list (ls (into d)) []);

  Run.register "module: main refused" (fun () ->
    let d = setup (fixture "main") in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 1;
    Run.eq ~show:show_list (codes out) [ "emit/module-main" ];
    Run.eq ~show:Fun.id (str_field "message" (the_diag "emit/module-main" out))
      "a module emitted with `--module` cannot define `main`; drop `--module` or move `main`";
    Run.eq ~show:show_list (ls (into d)) []);

  Run.register "module: test forms dropped" (fun () ->
    let d = setup (fixture "tests") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let s = ml d in
    lacks s "Nl_rt.Test";
    lacks s "let () =";
    Run.contains s "let twice");

  (* tests nested in a module or functor body are dropped too *)
  Run.register "module: nested test forms dropped" (fun () ->
    let d = setup (fixture "nested") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.eq ~show:show_list (codes out) [];
    let s = ml d in
    lacks s "Nl_rt.Test";
    Run.contains s "let twice";
    Run.contains s "let k2";
    let d = setup (fixture "nested") in
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.eq ~show:show_list (codes out) [];
    lacks (ml d) "Nl_rt.Test";
    lacks (ml d) "let () =");

  (* the file-level site is the file's own path, also when its module name is N-prefixed *)
  Run.register "module: file-level site of a digit-named file" (fun () ->
    let f = Testlib.tast_file ~name:"0001-length" "" in
    let span, _ = Nl.Emit_file.file_site ~path:"0001-length.nl" f in
    Run.eq ~show:Fun.id span.file "0001-length.nl");

  Run.register "module: / and mod inline div and rem" (fun () ->
    let d = setup (fixture "div") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let s = ml d in
    List.iter (Run.contains s) [ "module Nl_rt = struct"; "let div a b"; "let rem a b"; "Nl_rt.div" ];
    lacks s "let div_opt");

  Run.register "module: String.sub? inlines a String submodule" (fun () ->
    let d = setup (fixture "sub") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let s = ml d in
    Run.contains s "module String = struct";
    Run.contains s "let sub_opt s pos len");

  Run.register "module: --runtime-checks inlines check" (fun () ->
    let d = setup (fixture "check") in
    let code, out, _ = emit_module ~extra:[ "--runtime-checks" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "let check label ok");

  (* Nl_rt.Hash is tabled, so a hash deriver is inlined and needs no runtime *)
  Run.register "module: hash deriver inlines Hash" (fun () ->
    let d = setup (fixture "hash") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    Run.contains (ml d) "module Hash = struct";
    Run.contains (ml d) "let fold_int st x");
  (* Nl_rt.Pp is tabled, so a show deriver is inlined and needs no runtime *)
  Run.register "module: show deriver inlines Pp" (fun () ->
    let d = setup (fixture "show") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    Run.contains (ml d) "module Pp = struct";
    Run.contains (ml d) "let to_string pp x");

  (* Guard, Nl_rt_eio and the concrete Eio types are inlined; the
     libraries are derived from the emitted symbols and printed on stderr *)
  let strict = [ "-w"; "+a-4-9-40-41-42-44-45-70"; "-warn-error"; "+a" ] in
  let compiles ?(flags = strict) ?(pkgs = "eio,eio.unix") d =
    List.iter
      (fun f ->
        if Sys.file_exists (Filename.concat (into d) f) && not (ocamlfind_ok ~flags ~pkgs (into d) f) then
          failwith (Printf.sprintf "ocamlfind ocamlc -c %s failed:\n%s\n%s" f (read (Filename.concat (into d) (f ^ ".log"))) (ml d)))
      [ "m.mli"; "m.ml" ]
  in
  (* (catch) values, applied, partially applied and first-class,
     compile warning-clean *)
  let with_nli fx nli =
    let d = setup (fixture fx) in
    write (Filename.concat d nli) (Run.read ("nl/tests/unit/emit/module/" ^ nli));
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    compiles d;
    d
  in
  Run.register "module: a (catch) queue compiles under strict warnings" (fun () ->
    let d = with_nli "catch_queue" "queue.nli" in
    let s = ml d in
    Run.contains s "exception _ -> None";
    Run.contains s "Printexc.to_string e");
  Run.register "module: (catch) partial, labelled, unit, optional and first-class uses compile" (fun () ->
    ignore (with_nli "catch_misc" "lst.nli"));
  (* an abort raised while computing a (catch) call's argument propagates *)
  Run.register "module: an abort in a (catch) argument is not swallowed" (fun () ->
    let d = setup (fixture "catch_arg_abort") in
    write (Filename.concat d "lst.nli") (Run.read "nl/tests/unit/emit/module/lst.nli");
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    write (Filename.concat (into d) "drv.ml")
      "let () =\n  M.Nl_rt.in_test_child := true;\n  print_string (match M.f (-1) with Some _ -> \"some\" | None -> \"swallowed\" | exception M.Nl_rt.Aborted _ -> \"aborted\")\n";
    let log = Filename.concat (into d) "drv.log" in
    let cmd = Filename.quote_command "ocamlfind" [ "ocamlc"; "-linkpkg"; "m.ml"; "drv.ml"; "-o"; "drv.byte" ] ~stdout:log ~stderr:log in
    if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote (into d)) cmd) <> 0 then failwith ("compile failed:\n" ^ read log ^ ml d);
    let res = Filename.concat (into d) "drv.out" in
    ignore (Sys.command (Filename.quote_command (Filename.concat (into d) "drv.byte") [] ~stdout:res));
    Run.eq ~show:Fun.id (read res) "aborted");
  (* a typed-row .nli (five table tags, one path tag) compiles under
     strict warnings with [unix] linked, and runs: each named exception is that row's Error, an abort
     raised by nl code inside a callback propagates (the safety argument for callbacks), and a listed
     exception raised by the callback itself is caught (the documented consequence) *)
  Run.register "module: typed catch rows compile strict and catch exactly the named exceptions" (fun () ->
    let d = setup (fixture "catch_rows") in
    write (Filename.concat d "rows.nli") (Run.read "nl/tests/unit/emit/module/rows.nli");
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [ "total/todo" ]; (* boom's explicit todo, a warning *)
    Run.eq ~show:Fun.id err "nl: m links: unix\n";
    compiles ~pkgs:"eio,eio.unix,unix" d;
    lacks (ml d) "exception _";
    write (Filename.concat (into d) "drv.ml")
      "let p = Filename.concat Sys.argv.(1) \"missing\"\n\
       let say k ok = print_endline (k ^ (if ok then \" ok\" else \" bad\"))\n\
       let () =\n\
      \  M.Nl_rt.in_test_child := true;\n\
      \  say \"a\" (M.env \"NL_NO_SUCH_VAR_CATCH_ROWS\" = Error `Not_found);\n\
      \  say \"b\" (match M.num \"x\" with Error (`Failure _) -> true | Ok _ -> false);\n\
      \  say \"c\" (match M.rm p with Error (`Unix_error (\"No such file or directory\", \"unlink\", q)) -> q = p | _ -> false);\n\
      \  say \"d\" (match M.boom 1 with _ -> false | exception M.Nl_rt.Aborted _ -> true);\n\
      \  say \"e\" (M.each (fun _ -> raise Not_found) = Error `Not_found);\n\
      \  say \"f\" (M.pop () = Error `Empty);\n\
      \  say \"g\" (match M.cut \"abc\" with Error (`Invalid_argument _) -> true | Ok _ -> false);\n\
      \  say \"h\" (match M.del p with Error (`Sys_error _) -> true | _ -> false);\n\
      \  say \"i\" (M.each (fun x -> x + 1) = Ok [ 2; 3; 4 ]);\n\
      \  say \"j\" (match M.each (fun _ -> raise Exit) with _ -> false | exception Exit -> true);\n\
      \  say \"k\" (M.both \"NL_NO_SUCH_VAR_CATCH_ROWS\" = Error `Not_found);\n\
      \  say \"l\" (M.wide \"NL_NO_SUCH_VAR_CATCH_ROWS\" = Error `Not_found)\n";
    let log = Filename.concat (into d) "drv.log" in
    let cmd = Filename.quote_command "ocamlfind" [ "ocamlc"; "-package"; "unix"; "-linkpkg"; "m.ml"; "drv.ml"; "-o"; "drv.byte" ] ~stdout:log ~stderr:log in
    if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote (into d)) cmd) <> 0 then failwith ("compile failed:\n" ^ read log ^ ml d);
    let res = Filename.concat (into d) "drv.out" in
    ignore (Sys.command (Filename.quote_command (Filename.concat (into d) "drv.byte") [ d ] ~stdout:res));
    Run.eq ~show:Fun.id (read res) (String.concat "" (List.map (fun k -> k ^ " ok\n") [ "a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"; "k"; "l" ])));
  (* every table arm and an opaque multi-payload path tag compile under strict warnings
     (with --allow-runtime: a yojson row is refused without it), against a stand-in Mylib *)
  Run.register "module: every typed catch row arm compiles strict" (fun () ->
    let d = setup (fixture "catch_rows_all") in
    write (Filename.concat d "rows_all.nli") (Run.read "nl/tests/unit/emit/module/rows_all.nli");
    let code, out, err = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    Run.eq ~show:Fun.id err "nl: m links: eio unix yojson\n";
    write (Filename.concat (into d) "mylib.ml") "type ast = A of int\nexception E of ast * int\nexception G\nlet f (s : string) : int = String.length s\n";
    if not (ocamlfind_ok ~pkgs:"unix" (into d) "mylib.ml") then failwith (read (Filename.concat (into d) "mylib.ml.log"));
    compiles ~pkgs:"eio,eio.unix,unix,yojson" d;
    let flat s = Str.global_replace (Str.regexp "[ \n]+") " " s in
    let s = flat (ml d) in
    List.iter (fun (e : Nl.Catch_table.entry) -> Run.contains s ("exception " ^ e.pattern)) Nl.Catch_table.all;
    Run.contains s "exception Mylib.E (x1, x2) -> Error (`E (x1, x2))";
    lacks s "exception _");
  (* module mode for a yojson row (refused without --allow-runtime) and an Eio row (nl_rt.eio is
     inlined in module mode, so the arm's Eio. reference links eio, as an Nl_rt_eio use does) *)
  Run.register "module: a yojson row is refused, an Eio row links eio" (fun () ->
    let nli = "(val j : (-> string (result int (| (Json_error string)))) (shim \"String.length\") (catch Json_error))\n\
               (val i : (-> string (result int (| (Io string)))) (shim \"String.length\") (catch Io))\n" in
    let go src extra =
      let d = setup ("(import R (ocaml \"r.nli\"))\n" ^ src) in
      write (Filename.concat d "r.nli") nli;
      let code, out, err = emit_module ~extra d in
      (d, code, out, err)
    in
    let jsrc = "(fn g ((s : string)) : (result int (| (Json_error string))) (R.j s))\n" in
    let _, code, out, _ = go jsrc [] in
    Run.eq ~show:string_of_int code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.eq ~show:Fun.id (str_field "message" (the_diag "emit/runtime-needed" out))
      "`m.nl` needs the library `yojson`, which module mode cannot inline; pass `--allow-runtime` and add `yojson` to the target's libraries";
    let _, code, _, err = go jsrc [ "--allow-runtime" ] in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:Fun.id err "nl: m links: yojson\n";
    let d, code, out, err = go "(fn g ((s : string)) : (result int (| (Io string))) (R.i s))\n" [] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:Fun.id err "nl: m links: eio\n";
    lacks (ml d) "Nl_rt_eio";
    compiles d);
  (* a type shim holding a top-level [->] or [*] is parenthesised where it is
     applied, a type argument, a tuple component or an arrow side *)
  Run.register "module: a compound type shim is parenthesised" (fun () ->
    let d = setup (fixture "type_shim_compound") in
    write (Filename.concat d "compound.nli") (Run.read "nl/tests/unit/emit/module/compound.nli");
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    let flat s = Str.global_replace (Str.regexp "[ \n]+") " " s in
    let mli = flat (read (Filename.concat (into d) "m.mli")) in
    Run.contains mli "val g : (unit -> int) -> int";
    Run.contains mli "val h : (int * int) list -> int";
    Run.contains mli "val k : int -> (unit -> int) ->";
    compiles d);
  (* an inline record constructor exported by the sig prints in
     the .mli and both files compile under the strict flags *)
  Run.register "module: inline record constructor compiles" (fun () ->
    let d = setup (fixture "inline_record") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    Run.contains (read (Filename.concat (into d) "m.mli")) "| Rejected of { stdout : string; stderr : string }";
    Run.contains (ml d) "| Rejected of { stdout : string; stderr : string }";
    compiles d);
  Run.register "module: mutex in the body inlines Guard" (fun () ->
    let d = setup (fixture "mutex_body") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    let s = ml d in
    let rt = Str.search_forward (Str.regexp_string "module Nl_rt = struct") s 0 in
    let g = Str.search_forward (Str.regexp_string "module Guard = struct") s 0 in
    if g < rt then failwith "Guard outside Nl_rt";
    Run.contains s "v : 'a ref";
    lacks s "swap_lock";
    lacks (read (Filename.concat (into d) "m.mli")) "Nl_rt";
    Run.eq ~show:Fun.id err "";
    (* warning 69 (unused mutable field) must not fire: the field is a ref *)
    compiles d;
    (* no sig: the module's own inferred interface names the inlined Guard.t *)
    let d = setup (fixture "mutex") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    compiles ~flags:[] d);

  let mutex_in_sig fx =
    let d = setup (fixture fx) in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    let dg = the_diag "emit/runtime-needed" out in
    Run.eq ~show:Fun.id (str_field "message" dg)
      "`(mutex T)` cannot appear in the signature of an emitted module; keep the lock inside the module";
    (* at the sig item: line 2 of the fixture *)
    let line = match Option.bind (field "span" dg) (field "line") with Some (`Int l) -> l | _ -> 0 in
    Run.eq ~show:string_of_int line 2;
    Run.eq ~show:show_list (ls (into d)) []
  in
  Run.register "module: mutex in the sig is refused" (fun () -> mutex_in_sig "mutex_sig");
  Run.register "module: mutex under a function parameter in the sig is refused" (fun () -> mutex_in_sig "mutex_sig_fn");

  (* Process.capture inlines the failure definition into the
     Nl_rt_eio block; the module matches it and exports a variant of its own *)
  Run.register "module: Process.capture inlines the failure definition" (fun () ->
    let d = setup (fixture "process_capture") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    let s = ml d in
    let blk = Str.search_forward (Str.regexp_string "module Nl_rt_eio = struct") s 0 in
    let def = Str.search_forward (Str.regexp_string "type failure =") s 0 in
    (* ocamlformat lays the four constructors out one per line *)
    List.iter (Run.contains s) [ "| Missing of string"; "| Failed of int * string * string"; "| Signaled of int * string * string"; "| Not_run of string" ];
    let cap = Str.search_forward (Str.regexp_string "let capture") s 0 in
    if not (blk < def && def < cap) then failwith ("failure not inlined before capture:\n" ^ s);
    Run.contains s "Nl_rt_eio.Missing";
    Run.contains s "Nl_rt_eio.Failed";
    let flat s = Str.global_replace (Str.regexp "[ \n]+") " " s in
    let mli = flat (read (Filename.concat (into d) "m.mli")) in
    lacks mli "Nl_rt_eio";
    Run.contains mli "val classify : Eio_unix.Process.mgr_ty Eio.Resource.t -> string list -> outcome";
    Run.contains mli "| Rejected of { stdout : string; stderr : string }";
    Run.eq ~show:Fun.id err "nl: m links: eio eio.unix\n";
    compiles d);
  (* under a sig, the failure definition reached without capture (a match on its
     constructors, or only an annotation) builds no constructor: it must stay warning-37-free *)
  Run.register "module: Process.failure matched or annotated without capture compiles strictly" (fun () ->
    List.iter
      (fun fx ->
        let d = setup (fixture fx) in
        let code, out, err = emit_module d in
        Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
        Run.eq ~show:show_list (codes out) [];
        let s = ml d in
        List.iter (Run.contains s) [ "type failure ="; "| Failed of int * string * string"; "| Signaled of int * string * string"; "| Not_run of string" ];
        lacks s "let capture";
        compiles d)
      [ "process_match_only"; "process_annot_only" ]);
  let process_in_sig extra =
    let d = setup (fixture "process_sig") in
    let code, out, _ = emit_module ~extra d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    let dg = the_diag "emit/runtime-needed" out in
    Run.eq ~show:Fun.id (str_field "message" dg)
      "`Process.failure` cannot appear in the signature of an emitted module; match it inside the module";
    let line = match Option.bind (field "span" dg) (field "line") with Some (`Int l) -> l | _ -> 0 in
    Run.eq ~show:string_of_int line 2;
    Run.eq ~show:show_list (ls (into d)) []
  in
  Run.register "module: Process.failure in the sig is refused" (fun () -> process_in_sig []);
  (* Nl_rt_eio is inlined under --allow-runtime too, so the definition still cannot cross the sig *)
  Run.register "module: Process.failure in the sig is refused under --allow-runtime" (fun () -> process_in_sig [ "--allow-runtime" ]);

  (* every prelude type whose shim is under Nl_rt_eio., Nl_rt.Bounded., Nl_rt.Quota. or
     Nl_rt.Lazy_cell. is concrete, a row, or exempt (Nl_rt.Sql/Ui/Ui_test/Route_ui have no rows) *)
  Run.register "module: signature rows cover the inlined prelude types" (fun () ->
    let rec shims (m : Nl.Env.modenv) =
      Hashtbl.fold (fun _ (d : Nl.Env.tydecl) acc -> match d.tshim with Some s -> s :: acc | None -> acc) m.types []
      @ Hashtbl.fold (fun _ m acc -> shims m @ acc) m.modules []
    in
    let covered = List.map fst Nl.Rt_inline_eio.types @ List.map (fun (s, _, _, _) -> s) Nl.Emit_file.signature_forbidden in
    let watched s = List.exists (fun prefix -> String.starts_with ~prefix s) [ "Nl_rt_eio."; "Nl_rt.Bounded."; "Nl_rt.Quota."; "Nl_rt.Lazy_cell." ] in
    let all = List.sort_uniq compare (shims (Nl.Env.prelude ())) in
    (* a floor: an empty enumeration (a renamed tshim, a prelude load change) would pass the rest vacuously *)
    Run.eq ~show:string_of_bool (List.mem "Nl_rt_eio.kind" all) true;
    let n = List.length (List.filter watched all) in
    if n < 26 then failwith (Printf.sprintf "only %d watched shims in the prelude, expected >= 26" n);
    let missing = List.filter (fun s -> watched s && not (List.mem s covered || List.mem s Nl.Emit_file.signature_exempt)) all in
    Run.eq ~show:show_list missing [];
    (* the Nl_rt_eio definitions too, whether or not the prelude spells them; the exempt ones it never spells *)
    let defs = List.filter_map (fun (e : Nl.Rt_inline.entry) -> if e.kind = `Definition then Some e.sym else None) Nl.Rt_inline_eio.table in
    Run.eq ~show:show_list (List.filter (fun s -> not (List.mem s covered || List.mem s Nl.Emit_file.signature_exempt)) defs) [];
    Run.eq ~show:show_list (List.filter (fun s -> List.mem s all || not (List.mem s defs)) Nl.Emit_file.signature_exempt) []);
  let eio_rows_src =
    "(sig M\n  (val a : (-> Eio.Path.kind Eio.Path.kind))\n  (val b : (-> Eio.Path.read-error Eio.Path.read-error))\n  (val c : (-> (Stream.t int) (Stream.t int)))\n  (val d : (-> (Eio.Flight.t string string string) (Eio.Flight.t string string string)))\n  (val e : (-> Eio.Disk.t Eio.Disk.t)))\n\n(fn a ((x : Eio.Path.kind)) : Eio.Path.kind x)\n(fn b ((x : Eio.Path.read-error)) : Eio.Path.read-error x)\n(fn c ((x : (Stream.t int))) : (Stream.t int) x)\n(fn d ((x : (Eio.Flight.t string string string))) : (Eio.Flight.t string string string) x)\n(fn e ((x : Eio.Disk.t)) : Eio.Disk.t x)\n"
  in
  let eio_rows extra =
    let d = setup eio_rows_src in
    let code, out, _ = emit_module ~extra d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (List.map (str_field "message") (diags out))
      [ "`Eio.Path.kind` cannot appear in the signature of an emitted module; match it inside the module";
        "`Eio.Path.read-error` cannot appear in the signature of an emitted module; match it inside the module";
        "`Stream.t` cannot appear in the signature of an emitted module; keep the stream inside the module";
        "`Eio.Flight.t` cannot appear in the signature of an emitted module; keep the flight inside the module";
        "`Eio.Disk.t` cannot appear in the signature of an emitted module; keep the cache inside the module" ];
    Run.eq ~show:show_list (codes out) (List.init 5 (fun _ -> "emit/runtime-needed"));
    Run.eq ~show:show_list (ls (into d)) []
  in
  Run.register "module: Nl_rt_eio definitions in the sig are refused" (fun () -> eio_rows []);
  Run.register "module: Nl_rt_eio definitions in the sig are refused under --allow-runtime" (fun () -> eio_rows [ "--allow-runtime" ]);
  let nl_rt_rows_src =
    "(sig M\n  (val a : (-> (Bounded.Cache.t string int) (Bounded.Cache.t string int)))\n  (val b : (-> (Bounded.Queue.t int) (Bounded.Queue.t int)))\n  (val c : (-> Bounded.policy Bounded.policy))\n  (val d : (-> Bounded.added Bounded.added))\n  (val e : (-> Bounded.pushed Bounded.pushed))\n  (val f : (-> Quota.t Quota.t))\n  (val g : (-> Quota.spent Quota.spent))\n  (val h : (-> (Lazy.t int) (Lazy.t int))))\n\n(fn a ((x : (Bounded.Cache.t string int))) : (Bounded.Cache.t string int) x)\n(fn b ((x : (Bounded.Queue.t int))) : (Bounded.Queue.t int) x)\n(fn c ((x : Bounded.policy)) : Bounded.policy x)\n(fn d ((x : Bounded.added)) : Bounded.added x)\n(fn e ((x : Bounded.pushed)) : Bounded.pushed x)\n(fn f ((x : Quota.t)) : Quota.t x)\n(fn g ((x : Quota.spent)) : Quota.spent x)\n(fn h ((x : (Lazy.t int))) : (Lazy.t int) x)\n"
  in
  Run.register "module: Bounded, Quota and Lazy types in the sig are refused" (fun () ->
    let d = setup nl_rt_rows_src in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    let m nl advice = Printf.sprintf "`%s` cannot appear in the signature of an emitted module; %s" nl advice in
    Run.eq ~show:show_list (List.map (str_field "message") (diags out))
      [ m "Bounded.Cache.t" "keep the cache inside the module"; m "Bounded.Queue.t" "keep the queue inside the module";
        m "Bounded.policy" "choose it inside the module"; m "Bounded.added" "match it inside the module";
        m "Bounded.pushed" "match it inside the module"; m "Quota.t" "keep the quota inside the module";
        m "Quota.spent" "match it inside the module"; m "Lazy.t" "keep the cell inside the module" ];
    Run.eq ~show:show_list (codes out) (List.init 8 (fun _ -> "emit/runtime-needed"));
    Run.eq ~show:show_list (ls (into d)) []);
  Run.register "module: Bounded, Quota and Lazy types in the sig emit under --allow-runtime" (fun () ->
    let d = setup nl_rt_rows_src in
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let mli = read (Filename.concat (into d) "m.mli") in
    List.iter (Run.contains mli)
      [ "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Queue.t"; "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.added"; "Nl_rt.Bounded.pushed";
        "Nl_rt.Quota.t"; "Nl_rt.Quota.spent"; "Nl_rt.Lazy_cell.t" ];
    compiles ~pkgs:"eio,eio.unix,nl_rt" d);

  (* Outcome.t is inlined too: the .mli cannot name it, but under --allow-runtime Nl_rt is the library *)
  let outcome_src = "(sig M\n  (val f : (-> int (Outcome.t int string))))\n\n(fn f ((n : int)) : (Outcome.t int string) (Outcome.Done n))\n" in
  Run.register "module: Outcome.t in the sig is refused" (fun () ->
    let d = setup outcome_src in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.eq ~show:Fun.id (str_field "message" (the_diag "emit/runtime-needed" out))
      "`Outcome.t` cannot appear in the signature of an emitted module; match it inside the module";
    Run.eq ~show:show_list (ls (into d)) []);
  Run.register "module: Outcome.t in the sig emits under --allow-runtime" (fun () ->
    let d = setup outcome_src in
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "Nl_rt.Outcome.t");

  (* an import whose type mentions Outcome.t: its OCaml cannot name the
     module's inlined Nl_rt.Outcome.t *)
  let import_src = "(import Pay (ocaml \"pay.nli\"))\n(fn f ((n : int)) : string (match (Pay.create n) ((Outcome.Done s) s) ((Outcome.Refused e) e) ((Outcome.Unknown e) e)))\n" in
  let pay d = write (Filename.concat d "pay.nli") "(val create : (-> int (Outcome.t string string)))\n" in
  Run.register "module: an import mentioning Outcome.t is refused" (fun () ->
    let d = setup import_src in
    pay d;
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.contains (str_field "message" (the_diag "emit/runtime-needed" out)) "`Pay.create`";
    Run.eq ~show:show_list (ls (into d)) []);
  Run.register "module: an import mentioning Outcome.t emits under --allow-runtime" (fun () ->
    let d = setup import_src in
    pay d;
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "Pay.create");

  (* a Ui constructor named alone (no value or type symbol of its type) selects its
     variant's [`Type] entry; the module emits freestanding and compiles under strict warnings *)
  List.iter
    (fun (what, src, ctor, def) ->
      Run.register ("module: only " ^ what ^ " inlines its type") (fun () ->
        let d = setup src in
        let code, out, err = emit_module d in
        Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
        Run.eq ~show:show_list (codes out) [];
        let s = ml d in
        Run.contains s ctor;
        Run.contains s def;
        lacks err "links";
        compiles d))
    [ ("Ui.Idle", "(fn f ((n : int)) : int (match Ui.Idle (Ui.Idle n) (_ 0)))\n", "Nl_rt.Ui.Idle", "type ('k, 'r) slot =");
      ("Ui.Offline", "(fn f ((n : int)) : int (match Ui.Offline (Ui.Offline n) (_ 0)))\n", "Nl_rt.Ui.Offline", "type error =") ];

  Run.register "module: Eio.clock prints its concrete type and links eio" (fun () ->
    let d = setup (fixture "clock_only") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    let mli = read (Filename.concat (into d) "m.mli") in
    Run.contains mli "val now : float Eio.Time.clock_ty Eio.Resource.t -> float";
    Run.eq ~show:Fun.id err "nl: m links: eio\n";
    lacks err "nl_rt";
    lacks mli "Nl_rt_eio";
    Run.contains (ml d) "module Nl_rt_eio = struct";
    lacks (ml d) "module Nl_rt =";
    compiles d);

  (* Nl_rt.Deploy is inlined; a table-only program links nothing, a select program
     inlines Nl_rt_eio.deploy_select and links eio only; the inlined deploy types stay out of the signature and imports *)
  let deploy_table =
    "(val site : Deploy.table\n\
    \  (Deploy.table ~dev:(Deploy.dev-settings ~host:\"localhost\" ~port:5432 ~database:\"app\" ~user:\"app\" ~password_env:\"APP_PW\")\n\
    \    ~test:(Deploy.test-settings ~host:\"localhost\" ~port:5432 ~database:\"app_test\" ~user:\"app\" ~password_env:\"APP_PW\")\n\
    \    ~staging:Deploy.no-staging ~prod:Deploy.no-prod))\n\
     (fn label ((sel : Deploy.selected)) : string (match sel ((Deploy.Prod s) (Deploy.host s)) (_ (Deploy.name-of sel))))\n"
  in
  Run.register "module: a Deploy table-only program inlines Nl_rt.Deploy and links nothing" (fun () ->
    let d = setup deploy_table in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    Run.eq ~show:Fun.id err "";
    let s = ml d in
    Run.contains s "module Deploy = struct";
    Run.contains s "type settings =";
    Run.contains s "type selected =";
    Run.contains s "Nl_rt.Deploy.Prod";
    lacks s "Nl_rt_eio";
    lacks s "select_with";
    compiles d);
  Run.register "module: a Deploy.select program inlines Nl_rt_eio and links eio and eio.unix only" (fun () ->
    let d =
      setup
        (deploy_table
        ^ "(fn pick ((env : Eio.env)) : string (match (Deploy.select env site) ((Ok sel) (label sel)) ((Error e) (Format.to-string Deploy.pp-error e))))\n")
    in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:show_list (codes out) [];
    let s = ml d in
    Run.contains s "module Nl_rt_eio = struct";
    Run.contains s "let deploy_select";
    Run.contains s "let select_with";
    Run.contains s "let under_test";
    (* Eio.env is Eio_unix.Stdenv.base, so eio.unix as for any env-taking module; never nl_rt or nl_rt.eio *)
    Run.eq ~show:Fun.id err "nl: m links: eio eio.unix\n";
    compiles d);
  Run.register "module: Deploy.table in the sig is refused" (fun () ->
    let d = setup ("(sig M\n  (val site : Deploy.table)\n  (val label : (-> Deploy.selected string)))\n\n" ^ deploy_table) in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed"; "emit/runtime-needed" ];
    Run.eq ~show:show_list (List.map (str_field "message") (diags out))
      [ "`Deploy.table` cannot appear in the signature of an emitted module; keep the table inside the module";
        "`Deploy.selected` cannot appear in the signature of an emitted module; match it inside the module" ];
    Run.eq ~show:show_list (ls (into d)) []);
  Run.register "module: an import mentioning Deploy.settings is refused" (fun () ->
    let d = setup "(import Cfg (ocaml \"cfg.nli\"))\n(fn h ((u : unit)) : string (Deploy.host (Cfg.prod u)))\n" in
    write (Filename.concat d "cfg.nli") "(val prod : (-> unit (Deploy.settings Deploy.prod)))\n";
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.contains (str_field "message" (the_diag "emit/runtime-needed" out)) "mentions `Deploy.settings`";
    Run.eq ~show:show_list (ls (into d)) []);
  Run.register "module: Deploy rows" (fun () ->
    List.iter
      (fun sh -> if not (List.exists (fun (s, _, _, _) -> s = sh) Nl.Emit_file.signature_forbidden) then failwith sh)
      [ "Nl_rt.Deploy.settings"; "Nl_rt.Deploy.table"; "Nl_rt.Deploy.selected"; "Nl_rt.Deploy.error" ];
    Run.eq ~show:show_list
      (List.filter_map (fun ((p, n), _) -> if p = [ "Deploy" ] then Some n else None) Nl.Emit_file.inlined_import_types)
      [ "settings"; "table"; "selected"; "error" ];
    Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt_eio.deploy_select") "nl_rt.eio";
    Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt.Deploy.table") "nl_rt");
  (* the Route codec records are inlined like Deploy's *)
  Run.register "module: Route rows" (fun () ->
    List.iter
      (fun sh -> if not (List.exists (fun (s, _, _, _) -> s = sh) Nl.Emit_file.signature_forbidden) then failwith sh)
      [ "Nl_rt.Route_core.params"; "Nl_rt.Route_core.param"; "Nl_rt.Route_core.field" ];
    Run.eq ~show:show_list
      (List.filter_map (fun ((p, n), _) -> if p = [ "Route" ] then Some n else None) Nl.Emit_file.inlined_import_types)
      [ "params"; "param"; "field" ]);
  Run.register "module: a derived params codec inlines Route_core and compiles" (fun () ->
    let d = setup "(type st (| (Open (key \"open\")) Closed) (derive route-params to-req-json))\n(type q (record (id : int) (s : st) (t : (list Req.text))) (derive route-params to-req-json))\n(fn n ((k : int)) : int (+ k (List.length (Route.encode-params q-route-params {id 1 s Open t []}))))\n(fn body ((v : q)) : Req.text (Req.json-out-text (q-to-req-json v)))\n" in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    compiles d);

  Run.register "module: Eio.Path inlines Nl_rt_eio" (fun () ->
    let d = setup (fixture "eio_path") in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    let s = ml d in
    Run.contains s "module Nl_rt_eio = struct";
    Run.contains s "let load_opt";
    Run.contains s "let mtime_opt";
    let lets = Str.split (Str.regexp "\n") s |> List.filter (fun l -> String.starts_with ~prefix:"  let " l) in
    Run.eq ~show:show_list (List.map (fun l -> List.nth (String.split_on_char ' ' (String.trim l)) 1) lets) [ "load_opt"; "mtime_opt" ];
    let mli = read (Filename.concat (into d) "m.mli") in
    Run.contains mli "Eio.Fs.dir_ty Eio.Path.t";
    lacks mli "Nl_rt_eio";
    Run.eq ~show:Fun.id err "nl: m links: eio eio.unix\n";
    compiles d);

  (* string literals and comments are not references *)
  Run.register "module: the library scan skips literals and comments" (fun () ->
    Run.eq ~show:show_list
      (Nl.Emit_file.dotted_refs "let s = \"a Unix.x \\\" Str.y\" (* Eio.z (* Str.w *) Unix.v *) {|Eio_unix.u|} '\"' Eio.Path.load")
      [ "Eio.Path.load" ];
    let d = setup "(val s : string \"see Unix.time and Str.regexp\")\n" in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:Fun.id err "");

  Run.register "module: libraries_of_symbols" (fun () ->
    Run.eq ~show:show_list
      (Nl.Emit_file.libraries_of_symbols [ "Nl_rt_eio.now"; "Str.regexp"; "Eio.Path.load"; "Unix.time"; "Eio_unix.Stdenv.base"; "Nl_rt.div"; "List.map" ])
      [ "eio"; "eio.unix"; "str"; "unix" ];
    Run.eq ~show:show_list (Nl.Emit_file.libraries_of_symbols [ "Nl_rt.div"; "Eiox.y" ]) [];
    (* a (require ..) library is linked, not refused; (require eio) is the inlined nl_rt.eio, so nothing *)
    let d = setup "(require unix)\n(require eio)\n(fn twice ((n : int)) : int (* n 2))\n" in
    let code, out, err = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out ^ err) code 0;
    Run.eq ~show:Fun.id err "nl: m links: unix\n");

  Run.register "module: --allow-runtime" (fun () ->
    let d = setup (fixture "div") in
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let s = ml d in
    lacks s "module Nl_rt =";
    Run.contains s "Nl_rt.div";
    Run.eq ~show:show_list (codes out) [ "emit/runtime-used" ];
    let w = the_diag "emit/runtime-used" out in
    Run.eq ~show:Fun.id (str_field "severity" w) "warning";
    Run.eq ~show:Fun.id (str_field "message" w) "`m.nl` uses the nl runtime library `nl_rt` (div, rem); add it to the target";
    let d = setup (fixture "pure") in
    let code, out, _ = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:show_list (codes out) []);

  Run.register "module: target .ocamlformat honoured" (fun () ->
    let d = setup (fixture "wide") in
    write (Filename.concat (into d) ".ocamlformat") "version = 0.28.1\nprofile = default\nmargin = 160\n";
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "let combine (alpha : int) (beta : int) (gamma : int) (delta : int) : int = alpha + (beta + (gamma + (delta + (alpha + beta))))\n";
    let d = setup (fixture "wide") in
    let code, _, _ = emit_module d in
    Run.eq ~show:string_of_int code 0;
    Run.contains (ml d) "let combine (alpha : int) (beta : int) (gamma : int) (delta : int) : int =\n  alpha");

  Run.register "module: target .ocamlformat version mismatch" (fun () ->
    let d = setup (fixture "pure") in
    write (Filename.concat (into d) ".ocamlformat") "version = 0.0.1\n";
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 1;
    let m = str_field "message" (the_diag "emit/ocaml-error" out) in
    if not (String.starts_with ~prefix:"ocamlformat rejected the emitted .ml:" m) then failwith m;
    Run.eq ~show:show_list (ls (into d)) [ ".ocamlformat" ]);

  Run.register "module: json files and runtime" (fun () ->
    let d = setup (fixture "sig") in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 0;
    let r = result out in
    Run.eq ~show:show_list (strings (field "files" r)) [ "into/m.ml"; "into/m.mli" ];
    Run.eq ~show:show_list (strings (field "runtime" r)) [ "Nl_rt.div" ];
    let d = setup (fixture "pure") in
    let _, out, _ = emit_module d in
    Run.eq ~show:show_list (strings (field "runtime" (result out))) [];
    (* text mode: the written paths, one per line *)
    let d = setup (fixture "sig") in
    let code, out, _ = emit_module ~extra:[ "--format"; "text" ] d in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:Fun.id out "into/m.ml\ninto/m.mli\n");

  Run.register "module: --into the file's own directory" (fun () ->
    let d = setup (fixture "pure") in
    let code, out, _ = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "." ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.eq ~show:show_list (strings (field "files" (result out))) [ "./m.ml" ];
    Run.contains (read (Filename.concat d "m.ml")) "let twice");

  Run.register "module: a library-backed prelude module is refused" (fun () ->
    let d = setup (fixture "yojson") in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.eq ~show:Fun.id (str_field "message" (the_diag "emit/runtime-needed" out))
      "`m.nl` needs the library `yojson`, which module mode cannot inline; pass `--allow-runtime` and add `yojson` to the target's libraries";
    Run.eq ~show:show_list (ls (into d)) [];
    let code, out, err = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:string_of_int code 0;
    Run.eq ~show:Fun.id err "nl: m links: yojson\n";
    Run.eq (codes out <> []) (has (ml d) "Nl_rt"));

  (* an Mssql program reaches the Nl_rt_mssql shims: it needs nl_rt.mssql, never nl_rt.sql *)
  Run.register "module: an Mssql program needs nl_rt.mssql, not nl_rt.sql" (fun () ->
    let src =
      "(fn go ((c : (Mssql.conn Sql.rw)) (q : (Mssql.query unit unit (Sql.write Sql.any-conflict)))) : int (borrow c)\n\
      \  (match (Mssql.exec-count c q ()) ((Outcome.Done n) n) (_ 0)))\n"
    in
    let d = setup src in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    let m = str_field "message" (the_diag "emit/runtime-needed" out) in
    Run.contains m "`nl_rt.mssql`";
    lacks m "`nl_rt.sql`";
    Run.eq ~show:show_list (ls (into d)) [];
    let code, _, err = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:string_of_int code 0;
    Run.contains err "nl_rt.mssql";
    lacks err "nl_rt.sql ";
    lacks err "nl_rt.sql\n";
    Run.contains (ml d) "Nl_rt_mssql.exec_count");

  (* by shim prefix: a Web program reaches the Nl_rt_web shims, so it needs nl_rt.web (a separate
     library over Eio, never inlined) *)
  Run.register "module: a Web program needs nl_rt.web" (fun () ->
    let src = "(fn go ((r : Web.request)) : Web.response (Web.with-header \"x\" \"1\" (Web.text 200 \"ok\")))\n" in
    let d = setup src in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 1;
    Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
    Run.contains (str_field "message" (the_diag "emit/runtime-needed" out)) "`nl_rt.web`";
    Run.eq ~show:show_list (ls (into d)) [];
    let code, _, err = emit_module ~extra:[ "--allow-runtime" ] d in
    Run.eq ~show:string_of_int code 0;
    Run.contains err "nl_rt.web";
    Run.contains (ml d) "Nl_rt_web.with_header");

  (* by shim prefix: Sql.config-of needs nl_rt.sql and not nl_rt.mssql; Mssql.config-of the reverse *)
  List.iter
    (fun (call, need, lack, sym) ->
      Run.register (Printf.sprintf "module: a %s program needs %s, not %s" call need lack) (fun () ->
        let src =
          Printf.sprintf
            "(fn go ((env : Eio.env) (s : (Deploy.settings Deploy.prod))) : bool (match %s ((Ok _) true) ((Error _) false)))\n"
            (if call = "Sql.config-of" then "(Sql.config-of env s)" else "(Mssql.config-of env ~tls:Mssql.Off ~trust:Mssql.Trust-any s)")
        in
        let d = setup src in
        let code, out, _ = emit_module d in
        Run.eq ~show:string_of_int code 1;
        Run.eq ~show:show_list (codes out) [ "emit/runtime-needed" ];
        let m = str_field "message" (the_diag "emit/runtime-needed" out) in
        Run.contains m ("`" ^ need ^ "`");
        lacks m ("`" ^ lack ^ "`");
        let code, _, err = emit_module ~extra:[ "--allow-runtime" ] d in
        Run.eq ~show:string_of_int code 0;
        Run.contains err need;
        lacks err (lack ^ " ");
        lacks err (lack ^ "\n");
        Run.contains (ml d) sym))
    [ ("Sql.config-of", "nl_rt.sql", "nl_rt.mssql", "Nl_rt_sql.config_of");
      ("Mssql.config-of", "nl_rt.mssql", "nl_rt.sql", "Nl_rt_mssql.config_of") ];

  Run.register "module: source map skips the inlined runtime" (fun () ->
    let d = setup (fixture "inner") in
    let code, out, _ = emit_module d in
    Run.eq ~show:string_of_int code 0;
    let r = result out in
    let lines = Array.of_list (String.split_on_char '\n' (str_field "ocaml" r)) in
    Run.contains lines.(0) "module Nl_rt = struct";
    let entries = match field "map" r with Some (`List l) -> l | _ -> failwith "map" in
    if entries = [] then failwith "empty map";
    List.iter
      (fun e ->
        let line = match Option.bind (field "ml" e) (field "line") with Some (`Int l) -> l | _ -> failwith "line" in
        let l = lines.(line - 1) in
        if not (String.starts_with ~prefix:"module Inner" l || String.starts_with ~prefix:"let f" l) then
          failwith (Printf.sprintf "map line %d is %S" line l))
      entries);

  Run.register "module: project mode inlines no runtime" (fun () ->
    let o = match Nl.Emit_file.file (Testlib.tast_file ~name:"m" (fixture "div")) with Ok o -> o | Error _ -> failwith "emit" in
    Run.eq ~show:show_list o.runtime [];
    Run.eq ~show:show_list (List.map Nl.Diag.code o.warnings) [];
    lacks o.ml "module Nl_rt";
    Run.contains o.ml "Nl_rt.div");

  (* dotted imports emit their full OCaml path and build under a real dune *)
  Run.register "module: dotted imports build" (fun () ->
    let d = setup (fixture "import_dotted") in
    write (Filename.concat d "int32.nli") "(type t opaque)\n(val of_int : (-> int t))\n";
    write (Filename.concat d "int64.nli") "(type t opaque)\n(val of_int32 : (-> Stdlib.Int32.t t))\n(val to_string : (-> t string))\n";
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "Stdlib.Int64.of_int32 (Stdlib.Int32.of_int n)";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* a private sig type reaches the .mli as [= private]; the .ml is unchanged *)
  Run.register "module: private sig" (fun () ->
    let d = setup (fixture "private") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.eq ~show:show_list (ls (into d)) [ "m.ml"; "m.mli" ];
    let mli = read (Filename.concat (into d) "m.mli") in
    Run.contains mli "type zoom = private Zoom of int";
    Run.contains mli "type tile = private { z : zoom; x : int }";
    lacks mli "Nl_rt";
    lacks (ml d) "private";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* labelled parameters reach the .mli as OCaml labels and every in-file call
     (recursive, sibling, polymorphic recursive) is labelled: an unlabelled total application is
     warning 6, an error under dune's dev profile *)
  Run.register "module: labelled sig" (fun () ->
    let d = setup (fixture "labels") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let mli = read (Filename.concat (into d) "m.mli") in
    Run.contains mli "val matches : a:string -> b:string -> bool";
    Run.contains mli "val accept : source:string -> string -> bool";
    Run.contains mli "val count : n:int -> int";
    Run.contains mli "val len : xs:'a list -> int";
    Run.contains (ml d) "let matches ~(a : string) ~(b : string) : bool =";
    Run.contains (ml d) "count ~n:(n - 1)";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* functor applications, functor-parameter sigs and macro-internal vals keep
     their labels; the module builds *)
  Run.register "module: labelled functors and macro-internal vals build" (fun () ->
    let d = setup (fixture "labels_functor") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "X.f ~x:a";
    Run.contains (ml d) "A.g ~a:k";
    Run.contains (ml d) "val helper : x:int -> int (* macro-internal *)";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* optional parameters, omitted optionals, eta-contraction, annotated optional-arrow
     binders and the () parameter, under a real dune dev-profile build *)
  Run.register "module: labelled and optional parameters build warning-clean" (fun () ->
    let d = setup (fixture "labels_optional") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    let mli = Str.global_replace (Str.regexp "[ \n]+") " " (read (Filename.concat (into d) "m.mli")) in
    Run.contains mli "val respond : request:string -> ?headers:string list -> status:int -> body:string -> unit -> string";
    Run.contains mli "val nested : f:(name:string -> string) -> string";
    Run.contains mli "val f : a:int -> ?b:int -> ?c:int -> unit -> int";
    Run.contains (ml d) "let f ~(a : int) ?(b : int option) ?(c : int = 3) () : int =";
    Run.contains (ml d) "List.map (joinStrings ~joiner:\",\")";
    Run.contains (ml d) "f ~a:1 ?b:o ()";
    Run.contains (ml d) "fun (ys : (?o:int -> unit -> int) list) ->";
    Run.contains mli "type handler = { register : name:string -> string }";
    Run.contains mli "Simple of (location:string -> string)";
    Run.contains mli "type render = ?pad:char -> int -> string -> string";
    Run.contains mli "val drain : ?acc:int list -> int list -> int list";
    Run.contains (ml d) "?(acc : int list = [])";
    Run.contains (ml d) "h.register ~name:\"x\"";
    Run.contains (ml d) "let use_partial (n : int) : x:int -> int = partial n";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* a user lambda over a labelled call stays a fun (generalised:
     used at two types), a compiler eta over a refined .nli value keeps no warning-16 shape under
     --runtime-checks, a letrec with reordered recursive labels *)
  Run.register "module: labels shapes build under --runtime-checks" (fun () ->
    let d = setup (fixture "labels_shapes") in
    write (Filename.concat d "mq.nli")
      "(val m : (-> (~x : int) (?o : int) (~y : {v : int | (> v 0)}) int))\n\
       (val n : (-> (~x : int) (?o : int) (~y : {v : int | (> v x)}) int))\n\
       (val r : (-> (~x : int) (?o : int) (~y : int) {v : int | (> v 0)}))\n";
    let code, out, _ = emit_module ~extra:[ "--runtime-checks" ] d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (ml d) "fun z -> pair2 ~k:1 z";
    Run.contains (ml d) "Mq.m ~y:1";
    lacks (ml d) "fun ~x ?o -> Mq.m";
    Run.contains (ml d) "Nl_rt.check";
    Run.contains (ml d) "go ~a:b ~b:t";
    write (Filename.concat (into d) "mq.ml")
      "let m ~x ?(o = 0) ~y = x + o + y [@@warning \"-16\"]\nlet n ~x ?(o = 0) ~y = x + o + y [@@warning \"-16\"]\nlet r ~x ?(o = 0) ~y = x + o + y [@@warning \"-16\"]\n";
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e));

  (* dune's dev-profile defaults (no -warn-error -a): module output must be warning-clean *)
  Run.register "module: the emitted module builds warning-clean under dune's dev profile" (fun () ->
    let d = setup (fixture "build") in
    let code, out, _ = emit_module d in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    write (Filename.concat (into d) "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat (into d) "dune") "(library\n (name m))\n";
    match Nl.Tools.run_build (into d) with Ok () -> () | Error e -> failwith ("dune build: " ^ e))
