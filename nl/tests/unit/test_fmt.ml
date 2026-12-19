let fmt s = Nl.Fmt.format (Nl.Reader.read_string ~file:"t" s)

let init () =
  Run.register "fmt: flat when fits" (fun () -> Run.eq (fmt "( a   b\n c )") "(a b c)\n");
  Run.register "fmt: fn header and match clauses" (fun () ->
      Run.eq
        (fmt "(fn length ((l : (list a))) : int (match l ([] 0) ((:: _ t) (+ 1 (length t)))))")
        "(fn length ((l : (list a))) : int\n  (match l\n    ([] 0)\n    ((:: _ t) (+ 1 (length t)))))\n");
  Run.register "fmt: let bindings one per line" (fun () ->
      Run.eq
        (fmt "(fn f ((x : int)) : int (let ((a 1) (b 2)) (+ a b)))")
        "(fn f ((x : int)) : int\n  (let ((a 1)\n        (b 2))\n    (+ a b)))\n");
  Run.register "fmt: a commented file is refused, not stripped" (fun () ->
      let dir = Filename.temp_dir "nl-fmt" "" in
      Fun.protect
        ~finally:(fun () ->
          Array.iter (fun f -> Sys.remove (Filename.concat dir f)) (Sys.readdir dir);
          Unix.rmdir dir)
        (fun () ->
          let path = Filename.concat dir "c.nl" in
          let src = ";;; Doc.\n(val x : int 1) ; why\n(val y : int 2)" in
          Out_channel.with_open_bin path (fun oc -> output_string oc src);
          let r = Nl.Reader.read_string ~file:path src in
          Run.eq (List.map Nl.Diag.code r.diags) ["parse/comment"; "parse/comment"];
          let rc = Nl.Tools.fmt_files (Nl.Driver.default_opts ()) ~check:false [ path ] in
          Run.eq rc 1;
          Run.eq (In_channel.with_open_bin path In_channel.input_all) src));
  Run.register "fmt: idempotent and tree-preserving on a large sample file" (fun () ->
      let src = Run.read "nl/tests/unit/fmt/large-sample.nl" in
      let r = Nl.Reader.read_string ~file:"s" src in
      let once = Nl.Fmt.format r in
      let r2 = Nl.Reader.read_string ~file:"s" once in
      Run.eq (Nl.Fmt.format r2) once;
      Run.eq
        (List.for_all2 (fun a b -> Nl.Sexp.equal a.Nl.Sexp.form b.Nl.Sexp.form) r.tops r2.tops)
        true;
      List.iter (fun l -> assert (String.length l <= 100)) (String.split_on_char '\n' once));
  Run.register "fmt: deep nesting does not overflow" (fun () ->
      let s = String.make 5000 '(' ^ "x" ^ String.make 5000 ')' in
      let out = fmt s in
      let count c = String.fold_left (fun n d -> if d = c then n + 1 else n) 0 out in
      Run.eq (count '(') 5000;
      Run.eq (count ')') 5000;
      Run.eq (Nl.Reader.read_string ~file:"t" out).diags []);
  let stable name src expect =
    Run.register ("fmt: " ^ name) (fun () ->
        let r = Nl.Reader.read_string ~file:"t" src in
        let once = Nl.Fmt.format r in
        Run.eq once expect ~show:(Printf.sprintf "%S");
        let r2 = Nl.Reader.read_string ~file:"t" once in
        Run.eq (Nl.Fmt.format r2) once ~show:(Printf.sprintf "%S");
        Run.eq
          (List.for_all2 (fun a b -> Nl.Sexp.equal a.Nl.Sexp.form b.Nl.Sexp.form) r.tops r2.tops)
          true;
        Run.eq r.diags [];
        Run.eq r2.diags [])
  in
  stable "list after last child" "(a b\n)" "(a b)\n";
  stable "inner list breaks only on width" "(a (\n b c) d)" "(a (b c) d)\n";
  stable "string holding ; stays" "(a ( \"; c\"\n) b)" "(a (\"; c\") b)\n";
  stable "fn body keeps header"
    "(fn f ((x : int)) : int\n (+ x 1))"
    "(fn f ((x : int)) : int\n  (+ x 1))\n";
  Run.register "fmt: head line respects width" (fun () ->
      let ps = String.concat " " (List.init 4 (fun i -> Printf.sprintf "(pppppppppp%d : int)" i)) in
      let src = Printf.sprintf "(fn function_name (%s) : (result int string) (+ 1 2))" ps in
      let once = fmt src in
      List.iter (fun l -> assert (String.length l <= 100)) (String.split_on_char '\n' once);
      Run.contains once "(fn function_name (";
      Run.eq (fmt once) once)

let () = Run.register "fmt: a gadt with two constructors is laid out one per line" (fun () ->
  let src = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))" in
  let once = fmt src in
  Run.eq once "(type (expr a)\n  (gadt (Int ((n : int)) (expr int))\n    (Bool ((b : bool)) (expr bool))))\n";
  Run.eq (fmt once) once)
