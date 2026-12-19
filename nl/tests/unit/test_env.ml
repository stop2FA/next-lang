let id ?mark n = Nl.Ast.{ name = n; mark; loc = Nl.Loc.dummy; ipath = [] }
let sty (v : Nl.Env.value_info) = Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme)

let bad_form src =
  match Nl.Nli.parse ~file:"y.nli" src with
  | Error (d :: _) ->
      Run.eq (Nl.Diag.code d) "parse/bad-form";
      Run.eq d.primary.span.file "y.nli"
  | Error [] -> failwith "no diag"
  | Ok _ -> failwith ("accepted: " ^ src)

let init () =
  Run.register "nli: parse items" (fun () ->
      match
        Nl.Nli.parse ~file:"x.nli"
          "(type t opaque sendable (audit \"immutable\"))\n(val hd? : (-> (list a) (option a)) (shim \"Nl_rt.List.hd_opt\") (pure))"
      with
      | Ok [ NType { name = "t"; attrs = [ Sendable; Audit "immutable" ]; _ }; NVal { name = "hd?"; attrs = [ Shim "Nl_rt.List.hd_opt"; Pure ]; _ } ] -> ()
      | Ok _ -> failwith "shape"
      | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
  (* mssql.nli is types only; its query is Sql's OCaml record, its sqltype Sql's *)
  Run.register "nli: mssql.nli items and Sql.sqltype" (fun () ->
      let show = String.concat "; " in
      (match Nl.Nli.parse ~prelude:true ~file:"mssql.nli" (List.assoc "Mssql" Nl.Nli.prelude_files) with
      | Error ds -> failwith (Nl.Diag.code (List.hd ds))
      | Ok items ->
          let shim attrs = List.find_map (function Nl.Nli.Shim s -> Some s | _ -> None) attrs in
          Run.eq ~show
            (List.map
               (function
                 | Nl.Nli.NType { name; params; attrs; _ } ->
                     String.concat " " ((name :: params) @ [ Option.value (shim attrs) ~default:"-" ])
                     ^ (if List.mem Nl.Nli.Once attrs then " once" else "")
                 | Nl.Nli.NVal { name; _ } -> "val " ^ name)
               items)
            [ "query p r m Nl_rt.Sql.query"; "conn k Nl_rt_mssql.conn once"; "pool k Nl_rt_mssql.pool"; "config Nl_rt_mssql.config";
              "tls Nl_rt_mssql.tls"; "trust Nl_rt_mssql.trust"; "sqltype -";
              (* the query constructors and the shared readers *)
              "val read-query"; "val write-query"; "val batch-query"; "val read-batch-query"; "val read-flat-query"; "val text-of"; "val param-names";
              (* the running vals over nl_rt.mssql *)
              "val make-config"; "val config-of"; "val connect"; "val connect-read-only"; "val close"; "val fetch"; "val fetch-first?"; "val exec";
              "val exec-count"; "val transaction"; "val pool"; "val pool-read-only"; "val with-conn"; "val close-pool" ]);
      let root = Nl.Env.prelude () in
      let m n = Hashtbl.find root.modules n in
      let ctors md ty = List.sort compare (Hashtbl.fold (fun c (ci : Nl.Env.ctor_info) acc -> if ci.cty = ty then c :: acc else acc) (m md).ctors []) in
      Run.eq ~show (ctors "Sql" "sqltype")
        (List.sort compare [ "Bit"; "Int"; "Float"; "Decimal"; "Nvarchar"; "Varchar"; "Guid"; "Date"; "Datetime2"; "Datetimeoffset"; "Varbinary"; "Unsupported" ]);
      Run.eq ~show (ctors "Sql" "int-width") [ "I1"; "I2"; "I4"; "I8" ];
      Run.eq ~show (ctors "Sql" "float-width") [ "F4"; "F8" ];
      Run.eq ~show (ctors "Mssql" "tls") (List.sort compare [ "Off"; "Login-only"; "Required"; "Strict" ]);
      Run.eq ~show (ctors "Mssql" "trust") (List.sort compare [ "Ca-bundle"; "Fingerprint"; "Trust-any" ]);
      let tshim md n = (Hashtbl.find (m md).types n : Nl.Env.tydecl).tshim in
      Run.eq (tshim "Mssql" "query") (Some "Nl_rt.Sql.query");
      Run.eq (tshim "Sql" "sqltype") (Some "Nl_rt.Sql.sqltype"));
  (* the two capability reads from main's env *)
  Run.register "nli: Eio.Stdenv.stderr and Eio.Stdenv.getenv?" (fun () ->
      let root = Nl.Env.prelude () in
      let stdenv = Hashtbl.find (Hashtbl.find root.modules "Eio").modules "Stdenv" in
      let v n = Hashtbl.find stdenv.values n in
      Run.eq ~show:Fun.id (sty (v "stderr")) "(-> Eio.env Eio.sink)";
      Run.eq ~show:Fun.id (v "stderr").ml_name "Nl_rt_eio.stderr";
      Run.eq ~show:Fun.id (sty (v "getenv?")) "(-> Eio.env string (option string))";
      Run.eq ~show:Fun.id (v "getenv?").ml_name "Nl_rt_eio.getenv_opt";
      Run.eq (List.mem Nl.Nli.Pure (v "getenv?").attrs || List.mem Nl.Nli.Pure (v "stderr").attrs) false);
  (* exit takes the env capability, so no (effect ambient) *)
  Run.register "nli: Eio.Stdenv.exit takes Eio.env and is not ambient" (fun () ->
      let root = Nl.Env.prelude () in
      let stdenv = Hashtbl.find (Hashtbl.find root.modules "Eio").modules "Stdenv" in
      let v = Hashtbl.find stdenv.values "exit" in
      Run.eq ~show:Fun.id (sty v) "(-> Eio.env int unit)";
      Run.eq ~show:Fun.id v.ml_name "Nl_rt_eio.exit";
      Run.eq (List.mem Nl.Nli.Pure v.attrs || List.mem Nl.Nli.Effect_ambient v.attrs) false);
  Run.register "env: prelude loads and resolves" (fun () ->
      let env = Nl.Env.empty_module ~parent:None [ "T" ] in
      (match Nl.Env.lookup_value env (id "map") [ "List" ] with
      | Some v -> Run.eq (sty v) "(-> (-> a b) (list a) (list b))"
      | None -> failwith "List.map");
      Run.eq (Option.is_none (Nl.Env.lookup_value env (id "hd") [ "List" ])) true;
      Run.eq (Option.is_some (Nl.Env.lookup_value env (id "hd?") [ "List" ])) true;
      Run.eq (Option.is_some (Nl.Env.lookup_value env (id "+") [])) true);
  Run.register "env: marks" (fun () ->
      let env = Nl.Env.empty_module ~parent:None [ "T" ] in
      Nl.Env.add_value env "helper" { scheme = Nl.Ty.generalize 0 Nl.Ty.int_; ml_name = "helper"; attrs = []; wty = None; origin = `Prelude; vpath = [] };
      let env' = Nl.Env.bind_local env (id "helper") Nl.Ty.string_ in
      (match Nl.Env.lookup_value env' (id "helper") [] with Some v -> Run.eq (sty v) "string" | None -> failwith "local");
      (match Nl.Env.lookup_value env' (id ~mark:1 "helper") [] with Some v -> Run.eq (sty v) "int" | None -> failwith "marked"));
  Run.register "nli: prelude files parse cleanly; ? vals carry shims" (fun () ->
      (* the prelude is the trusted base and is parsed as such: its Html.of-req/to-string and
         Url.of-req?/to-string pairs are the gates the provenance rule would otherwise refuse *)
      Run.eq (List.mem_assoc "" Nl.Nli.prelude_files) true;
      Run.eq (List.length Nl.Nli.prelude_files >= 9) true;
      List.iter
        (fun (m, src) ->
          match Nl.Nli.parse ~prelude:true ~file:(m ^ ".nli") src with
          | Error ds -> failwith (m ^ ": " ^ String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.message) ds))
          | Ok items ->
              List.iter
                (function
                  | Nl.Nli.NVal { name; attrs; _ } ->
                      let q = String.length name > 1 && name.[String.length name - 1] = '?' in
                      if q && not (List.exists (function Nl.Nli.Shim _ -> true | _ -> false) attrs) then
                        failwith (m ^ "." ^ name ^ " lacks a shim")
                  | _ -> ())
                items)
        Nl.Nli.prelude_files);
  Run.register "nli: bad attribute order / unknown attribute" (fun () ->
      bad_form "(val f : int (pure) (shim \"X.f\"))";
      bad_form "(val f : int (frobnicate))";
      bad_form "(val f : int (shim \"a\") (shim \"b\"))";
      bad_form "(type t opaque (audit \"x\") sendable)";
      bad_form "(val f int)");
  (* (countable) is a val attribute after (pure), before (affine ..) *)
  Run.register "nli: (countable) parses, loads, and is a val-only attribute" (fun () ->
      (match Nl.Nli.parse ~file:"c.nli" "(val q : (-> int int) (shim \"X.q\") (pure) (countable) (target ocaml))\n(val r : int (shim \"X.r\"))" with
      | Ok ([ NVal { attrs = [ Shim "X.q"; Pure; Countable; Target "ocaml" ]; _ }; NVal { attrs = [ Shim "X.r" ]; _ } ] as items) ->
          let m = Nl.Env.new_modenv () in
          Nl.Env.load_nli ~origin:`Prelude ~modpath:[ "C" ] m items;
          let e = Nl.Env.empty_module ~parent:None [ "T" ] in
          Nl.Env.add_module e "C" m;
          let countable n = match Nl.Env.lookup_value e (id n) [ "C" ] with Some v -> Nl.Env.countable v | None -> failwith n in
          Run.eq (countable "q") true;
          Run.eq (countable "r") false
      | Ok _ -> failwith "shape"
      | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
      bad_form "(val q : int (countable) (pure))";
      bad_form "(val q : int (target ocaml) (countable))";
      bad_form "(val q : int (countable) (countable))";
      bad_form "(val q : int (countable x))";
      bad_form "(type t opaque (countable))");
  Run.register "env: dotted val lands in nested module" (fun () ->
      match Nl.Nli.parse ~file:"e.nli" "(type env opaque)\n(val Stdenv.stdout : (-> env int))" with
      | Error _ -> failwith "parse"
      | Ok items ->
          let m = Nl.Env.new_modenv () in
          Nl.Env.load_nli ~origin:`Prelude ~modpath:[ "Eio" ] m items;
          let e = Nl.Env.empty_module ~parent:None [ "T" ] in
          Nl.Env.add_module e "Eio" m;
          (match Nl.Env.lookup_value e (id "stdout") [ "Eio"; "Stdenv" ] with
          | Some v ->
              Run.eq ~show:Fun.id (sty v) "(-> Eio.env int)";
              Run.eq ~show:Fun.id v.ml_name "Eio.Stdenv.stdout"
          | None -> failwith "Eio.Stdenv.stdout");
          Run.eq (Option.is_none (Nl.Env.lookup_value e (id "stdout") [ "Eio" ])) true;
          Run.eq (Option.is_some (Nl.Env.lookup_type e [ "Eio" ] "env")) true);
  Run.register "env: shim becomes ml_name; attrs registered" (fun () ->
      let e = Nl.Env.empty_module ~parent:None [ "T" ] in
      match Nl.Env.lookup_value e (id "hd?") [ "List" ] with
      | Some v ->
          Run.eq v.ml_name "Nl_rt.List.hd_opt";
          Run.eq (List.mem Nl.Nli.Pure v.attrs) true
      | None -> failwith "List.hd?");
  Run.register "env: open_module makes names visible" (fun () ->
      let e = Nl.Env.empty_module ~parent:None [ "T" ] in
      let l = Option.get (Nl.Env.lookup_module e [ "List" ]) in
      Run.eq (Option.is_none (Nl.Env.lookup_value e (id "fold_left") [])) true;
      let e' = Nl.Env.open_module e l in
      match Nl.Env.lookup_value e' (id "fold_left") [] with
      | Some v -> Run.eq (sty v) "(-> (-> a b a) a (list b) a)"
      | None -> failwith "fold_left after open");
  (* an open is positional (03 §4.5), as the emitted OCaml open is *)
  Run.register "env: open shadows earlier definitions, later definitions shadow the open" (fun () ->
      let vi ml = { Nl.Env.scheme = Nl.Ty.generalize 0 Nl.Ty.int_; ml_name = ml; attrs = []; wty = None; origin = `Prelude; vpath = [] } in
      let td n = { Nl.Env.tshim = None; tpath = { Nl.Ty.modpath = [ n ]; name = "t" }; tparams = []; tdef = `Abstract; tphantom = []; tonce = false; ttarget = None } in
      let s = Nl.Env.empty_module ~parent:None [ "S" ] in
      Nl.Env.add_value s "get" (vi "S.get");
      Nl.Env.add_value s "late" (vi "S.late");
      Nl.Env.add_type s "t" (td "S");
      let e = Nl.Env.empty_module ~parent:None [] in
      Nl.Env.add_value e "get" (vi "get");
      Nl.Env.add_type e "t" (td "F");
      let e = Nl.Env.open_module e (Nl.Env.current_modenv s) in
      Nl.Env.add_value e "late" (vi "late");
      let ml n = match Nl.Env.lookup_value e (id n) [] with Some v -> v.ml_name | None -> "?" in
      Run.eq ~show:Fun.id (ml "get") "S.get";
      Run.eq ~show:Fun.id (ml "late") "late";
      Run.eq ~show:Fun.id
        (match Nl.Env.lookup_type e [] "t" with Some d -> String.concat "." d.tpath.modpath | None -> "?")
        "S");
  Run.register "env: add_value appends to order; local_names" (fun () ->
      let e = Nl.Env.empty_module ~parent:None [ "T" ] in
      let vi = { Nl.Env.scheme = Nl.Ty.generalize 0 Nl.Ty.int_; ml_name = "a"; attrs = []; wty = None; origin = `Prelude; vpath = [] } in
      Nl.Env.add_value e "a" vi;
      Nl.Env.add_value e "b" vi;
      let m = Nl.Env.lookup_module e [] in
      ignore m;
      let e1 = Nl.Env.bind_local e (id "x") Nl.Ty.int_ in
      let e2 = Nl.Env.bind_local e1 (id ~mark:3 "y") Nl.Ty.int_ in
      Run.eq (Nl.Env.local_names e2) [ ("y", Some 3); ("x", None) ];
      Run.eq (Nl.Env.local_names e) [];
      Run.eq (Nl.Env.current_order e) [ "a"; "b" ]);
  Run.register "env: prelude types of key items" (fun () ->
      let e = Nl.Env.empty_module ~parent:None [ "T" ] in
      let chk m n t =
        match Nl.Env.lookup_value e (id n) m with Some v -> Run.eq ~show:Fun.id (sty v) t | None -> failwith n
      in
      chk [ "List" ] "init" "(-> int (-> int a) (list a))";
      chk [ "List" ] "assoc?" "(-> a (list (tuple a b)) (option b))";
      chk [ "List" ] "sort" "(-> (-> a a int) (list a) (list a))";
      chk [ "List" ] "fold_right" "(-> (-> a b b) (list a) b b)";
      chk [ "String" ] "split_on_char" "(-> char string (list string))";
      chk [ "Int" ] "of_float" "(-> float (option int))";
      chk [ "Option" ] "value" "(-> (option a) a a)";
      chk [ "Result" ] "map" "(-> (-> a b) (result a c) (result b c))";
      chk [] "ref" "(-> a (ref a))";
      chk [] "::" "(-> a (list a) (list a))");
  Run.register "env: shims and purity of prelude values" (fun () ->
      let e = Nl.Env.empty_module ~parent:None [ "T" ] in
      let attrs m n = match Nl.Env.lookup_value e (id n) m with Some v -> v.attrs | None -> failwith n in
      let shim m n = List.find_map (function Nl.Nli.Shim p -> Some p | _ -> None) (attrs m n) in
      Run.eq ~show:(fun x -> Option.value x ~default:"-") (shim [ "Char" ] "to_string") (Some "Nl_rt.Char.to_string");
      Run.eq ~show:(fun x -> Option.value x ~default:"-") (shim [ "List" ] "nth?") (Some "Nl_rt.List.nth_opt");
      List.iter
        (fun n -> if List.mem Nl.Nli.Pure (attrs [ "Array" ] n) then failwith ("pure " ^ n))
        [ "length"; "to_list"; "get?"; "set?"; "get!"; "set!"; "map"; "iter"; "fold_left" ];
      if List.mem Nl.Nli.Pure (attrs [] "ref") then failwith "ref pure";
      if Option.is_none (Nl.Env.lookup_type e [] "list") then failwith "list type";
      if Option.is_none (Nl.Env.lookup_type e [ "Seq" ] "t") then failwith "Seq.t";
      match Nl.Nli.parse ~file:"s.nli" "(type t opaque (shim \"X.y\"))" with
      | Ok items -> (
          let m = Nl.Env.new_modenv () in
          Nl.Env.load_nli ~origin:`Prelude ~modpath:[ "X" ] m items;
          match Hashtbl.find_opt m.types "t" with
          | Some d -> Run.eq d.tshim (Some "X.y")
          | None -> failwith "type t")
      | Error _ -> failwith "parse")

let () =
  Run.register "nli: dotted type names live in the nested module" (fun () ->
      let root = Nl.Env.new_modenv () in
      (match Nl.Nli.parse ~file:"yojson.nli" "(type Safe.t opaque (shim \"Yojson.Safe.t\"))" with
      | Ok items -> Nl.Env.load_nli ~origin:`Prelude ~modpath:[ "Yojson" ] (Nl.Env.get_module root [ "Yojson" ]) items
      | Error _ -> failwith "parse");
      let env = { (Nl.Env.empty_module ~parent:None [ "T" ]) with prelude_env = root } in
      (match Nl.Env.lookup_type env [ "Yojson"; "Safe" ] "t" with
      | Some d ->
          Run.eq d.tshim (Some "Yojson.Safe.t");
          Run.eq d.tpath { Nl.Ty.modpath = [ "Yojson"; "Safe" ]; name = "t" }
      | None -> failwith "Yojson.Safe.t");
      Run.eq (Option.is_none (Nl.Env.lookup_type env [ "Yojson" ] "t")) true)

(* origins, written types, imports, send/missing-audit *)
let () =
  Run.register "env: prelude values carry their written type and origin" (fun () ->
      let root = Nl.Env.prelude () in
      match Hashtbl.find_opt (Nl.Env.get_module root [ "List" ]).values "map" with
      | Some { origin = `Prelude; wty = Some (Nl.Ast.TArrow _); _ } -> ()
      | Some _ -> failwith "origin or wty"
      | None -> failwith "List.map");
  Run.register "env: an imported .nli value has origin Import" (fun () ->
      let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nl-origin-%d" (Unix.getpid ())) in
      (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
      Out_channel.with_open_bin (Filename.concat dir "z.nli") (fun oc ->
          output_string oc "(val of_int : (-> int t) sendable (audit \"pure\"))\n(type t opaque sendable (audit \"immutable\"))\n");
      let src = "(import Z (ocaml \"z.nli\"))\n(fn f () : Z.t (Z.of_int 1))" in
      match Testlib.run ~file:(Filename.concat dir "t.nl") src with
      | Some file, _ -> (
          (match file.tops with
          | [ Nl.Tast.TFn [ { body = { e = App ({ e = Var { nli = Some { origin = `Import "z.nli"; _ }; _ }; _ }, _); _ }; _ } ] ] -> ()
          | _ -> failwith "Var nli");
          match file.imports with
          | [ { imodule = "Z"; iitems = [ i1; i2 ]; _ } ] ->
              let sp = function Nl.Nli.NType { span; _ } | NVal { span; _ } -> span in
              Run.eq (String.ends_with ~suffix:"z.nli" (sp i1).file && String.ends_with ~suffix:"z.nli" (sp i2).file) true;
              Run.eq ((sp i1).start.line, (sp i2).start.line) (1, 2)
          | _ -> failwith "imports")
      | None, _ -> failwith "did not type");
  Run.register "nli: sendable without audit is send/missing-audit, an empty audit parse/bad-form" (fun () ->
      List.iter
        (fun (src, code) ->
          match Nl.Nli.parse ~file:"y.nli" src with
          | Error [ d ] -> Run.eq (Nl.Diag.code d) code
          | _ -> failwith ("expected " ^ code ^ ": " ^ src))
        [ ("(type t opaque sendable)", "send/missing-audit"); ("(type t opaque sendable (audit \"\"))", "parse/bad-form") ])
