(* an unbound name that looks like a prelude path names the nearest items and the command that lists
   the module (nl sig, which takes dotted prelude paths and lists submodules); a user module gets no such hint. *)

let titles src =
  match Testlib.diags src with
  | [ d ] ->
      Run.eq ~show:Fun.id d.code "type/unbound";
      List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes
  | l -> failwith (Printf.sprintf "%s: %d diagnostics" src (List.length l))

let replacements src =
  match Testlib.diags src with
  | [ d ] -> List.concat_map (fun (f : Nl.Diag.fix) -> List.filter_map (function Nl.Diag.Replace r -> Some r.replace | _ -> None) f.edits) d.fixes
  | _ -> failwith src

let show = String.concat " ;; "
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false

let init () =
  Run.register "discover: a near miss under a prelude module names its nearest items and nl sig" (fun () ->
    let t = titles "(fn f ((p : Eio.path)) : (list string) (Eio.Path.read-dirs p))" in
    Run.eq ~show t
      [ "use Eio.Path.read-dir"; "nearest in Eio.Path: read-dir, mkdirs, open-dir?, read-range, load-max; list them all with: nl sig Eio.Path" ]);
  Run.register "discover: a name far from every item still lists the nearest five" (fun () ->
    let t = titles "(fn f () : int (Eio.Path.wibble-wobble 1))" in
    match List.rev t with
    | last :: _ ->
        if not (String.starts_with ~prefix:"nearest in Eio.Path: " last && has last "; list them all with: nl sig Eio.Path") then failwith (show t)
    | [] -> failwith "no fix");
  Run.register "discover: a near miss of a prelude submodule is corrected" (fun () ->
    let src = "(fn f ((m : Eio.mgr)) : int (match (Eio.Proces.capture m [\"true\"]) ((Ok _) 0) ((Error _) 1)))" in
    Run.eq ~show (replacements src) [ "Eio.Process.capture" ];
    let t = titles src in
    if not (List.exists (fun s -> String.starts_with ~prefix:"Eio.Proces is not a prelude module; nearest in Eio.Process: capture" s && has s "nl sig Eio.Process") t)
    then failwith (show t));
  Run.register "discover: an unqualified prelude suggestion names nl sig of its module" (fun () ->
    Run.eq ~show (titles "(fn k ((l : (list int))) : int (lenght l))") [ "use Array.length"; "list Array's items with: nl sig Array" ]);
  Run.register "discover: an OCaml spelling keeps its single hint" (fun () ->
    Run.eq ~show (titles "(fn k ((l : (list int))) : int (List.hd l))") [ "use List.hd?" ]);
  Run.register "discover: a user module's unbound item gets no prelude hint" (fun () ->
    let t = titles "(module Mm\n  (fn g ((x : int)) : int x))\n\n(fn f ((y : int)) : int (Mm.gg y))\n" in
    Run.eq ~show t [ "use Mm.g" ];
    if List.exists (fun s -> has s "nl sig") t then failwith (show t));
  Run.register "discover: nl sig takes a dotted prelude path and lists submodules" (fun () ->
    let names m = List.map (fun (i : Nl.Tools.item) -> (i.kind, i.name)) (Nl.Tools.prelude_items m) in
    let path = names "Eio.Path" in
    List.iter (fun n -> if not (List.mem ("val", n) path) then failwith ("Eio.Path lacks " ^ n)) [ "open-in"; "load"; "read-range" ];
    if not (List.mem ("type", "fs-error") path) then failwith "Eio.Path lacks the type fs-error";
    let eio = names "Eio" in
    List.iter (fun n -> if not (List.mem ("module", n) eio) then failwith ("Eio lacks module " ^ n)) [ "Path"; "Process"; "Flow"; "Clock" ];
    let p = List.find (fun (i : Nl.Tools.item) -> i.kind = "module" && i.name = "Process") (Nl.Tools.prelude_items "Eio") in
    if not (String.starts_with ~prefix:"(sig " p.ty && has p.ty "(val capture : ") then failwith p.ty;
    (* a variant type lists its constructors with their arguments; a refined argument prints as declared *)
    let item m kind n = List.find (fun (i : Nl.Tools.item) -> i.kind = kind && i.name = n) (Nl.Tools.prelude_items m) in
    Run.eq ~show:Fun.id (item "Eio.Process" "type" "failure").ty
      "(type failure (| (Missing string) (Failed int string string) (Signaled int string string) (Not-run string)))";
    Run.eq ~show:Fun.id (item "Eio.Flow" "val" "read-some").ty
      "(-> Eio.source (~max : {n : int | (and (> n 0) (<= n 16777216))}) (result (option string) Eio.Path.fs-error))";
    Run.eq ~show:Fun.id (item "Eio.Flow" "val" "read-source").ty "(-> Eio.source string)";
    Run.eq ~show:Fun.id (item "List" "val" "length").ty "(-> (l : (list a)) {n : int | (= n (len l))})";
    (* type variables are named in reading order, as Ty.to_string names them *)
    Run.eq ~show:Fun.id (item "Eio.Fiber" "val" "map").ty "(-> (?max_fibers : {n : int | (> n 0)}) (-> a b) (list a) (list b))";
    match Nl.Tools.prelude_items "Eio.Nope" with
    | exception Nl.Tools.Usage m -> Run.eq ~show:Fun.id m "Eio.Nope is neither a file nor a prelude module"
    | _ -> failwith "Eio.Nope listed");
  (* for every prelude module, each val line of nl sig equals its .nli declaration (the
     written type printed by Ast.ty_text) and each type line its .nli head and, for a variant or an alias, its
     definition, modulo whitespace and module qualification (every "M." prefix dropped on both sides). Not covered:
     a record's fields and a GADT's constructors (nl sig prints the head only), the type's attributes (opaque,
     sendable, shim) and the error row of a (result T (| ..)) written with a row, which Ty prints in its own order.
     The test has two limits: both sides read the same embedded .nli, so this guards the printer, not the
     .nli itself (a wrong declaration passes); and the normaliser drops every module qualifier, so a wrong qualifier
     passes too. *)
  Run.register "discover: every prelude nl sig line equals its .nli declaration" (fun () ->
    let norm s =
      let s = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' | '\t' -> ' ' | c -> c) s))) in
      Str.global_replace (Str.regexp "\\b[A-Z][A-Za-z0-9_]*\\.") "" s
    in
    let bad = ref [] and seen = ref 0 in
    List.iter
      (fun (mname, src) ->
        if mname <> "" then
          match Nl.Nli.parse_with_examples ~prelude:true ~file:(String.uncapitalize_ascii mname ^ ".nli") src with
          | Error _ -> bad := (mname ^ ": the .nli does not parse") :: !bad
          | Ok (items, _) ->
              let split name =
                match String.rindex_opt name '.' with
                | Some i -> (mname ^ "." ^ String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
                | None -> (mname, name)
              in
              let line m kind n =
                match List.find_opt (fun (i : Nl.Tools.item) -> i.kind = kind && i.name = n) (Nl.Tools.prelude_items m) with
                | Some i -> Some i.ty
                | None -> None
              in
              List.iter
                (fun it ->
                  let m, kind, n, want =
                    match it with
                    | Nl.Nli.NVal { name; ty; _ } -> let m, n = split name in (m, "val", n, Nl.Ast.ty_text ty)
                    | Nl.Nli.NType { name; params; def; _ } ->
                        let m, n = split name in
                        let def = match def with Some (Nl.Ast.Variant _ | Nl.Ast.Alias _) -> Option.map Nl.Ast.tydef_text def | _ -> None in
                        (m, "type", n, Nl.Tools.type_text n params def)
                  in
                  incr seen;
                  match line m kind n with
                  | Some got when norm got = norm want -> ()
                  | Some got -> bad := Printf.sprintf "%s %s.%s: nl sig %s, .nli %s" kind m n got want :: !bad
                  | None -> bad := Printf.sprintf "%s %s.%s: not listed by nl sig" kind m n :: !bad)
                items)
      Nl.Nli.prelude_files;
    if !bad <> [] then failwith (Printf.sprintf "%d of %d lines differ:\n%s" (List.length !bad) !seen (String.concat "\n" (List.rev !bad))))
