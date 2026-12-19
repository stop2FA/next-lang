(* OCaml emission of a whole file (11): the name checks that precede printing (collisions,
   captures), the findlib libraries, ocamlformat, the source map, and [bin/main.ml]. [Emit]
   prints the items; [file] builds its [Emit.ectx] from the file. *)

open Tast

(* [Project]: the file of a dune project (--out, nl test, nl check). [Module]: a drop-in module written
   beside existing OCaml in [into] (11 §5, nl emit --module): test forms dropped, no [main], and the
   Stdlib-only runtime helpers it uses inlined as a local [module Nl_rt] unless [allow_runtime]. *)
type mode = Project | Module of { into : string; allow_runtime : bool }

(* [runtime]: the Nl_rt / Nl_rt_eio symbols the emitted body references, sorted and unique ([] in
   project mode); [warnings]: emit/runtime-used (module mode only); [links]: module mode's findlib
   libraries, derived from the emitted symbols plus the (require ..) items, sorted ([] in project mode). *)
type output = {
  ml : string;
  mli : string option;
  map : (Loc.span * (int * int)) list;
  runtime : string list;
  warnings : Diag.t list;
  links : string list;
}

let sprintf = Printf.sprintf
let concat = String.concat
let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

(* ---------- names ---------- *)

let rec pat_binders = function
  | PWild | PLit _ -> []
  | PVar n -> [ n ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps -> List.concat_map pat_binders ps
  | POr (p :: _) -> pat_binders p
  | POr [] -> []
  | PCons (a, b) -> pat_binders a @ pat_binders b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, n) -> pat_binders p @ [ n ]

(* Binder groups inside an expression (11 §5 "one scope" includes locals): a let's or let?'s
   binders, a letrec's names, each lambda's or letrec fn's parameters, one clause's pattern. *)
let local_scopes (e : expr) : (string * Loc.span * int list) list list =
  let out = ref [] in
  let group (at : expr) names = if List.length names > 1 then out := List.map (fun n -> (n, at.loc, at.path)) names :: !out in
  let visit (e : expr) =
    match e.e with
    | Lambda (ps, _) -> group e (List.map fst ps)
    | Let (bs, _) -> group e (List.concat_map (fun (p, _) -> pat_binders p) bs)
    | LetQ { binds; _ } -> group e (List.concat_map (fun (p, _, _) -> pat_binders p) binds)
    | Letrec (fs, _) ->
        group e (List.map (fun (n, _, _, _) -> n) fs);
        List.iter (fun (_, ps, _, _) -> group e (List.map fst ps)) fs
    | Match (_, cls) -> List.iter (fun (cl : clause) -> group cl.body (pat_binders cl.pat)) cls
    | Parallel { binds; _ } -> group e (List.map fst binds)
    | _ -> ()
  in
  Infer.iter_expr visit e;
  List.rev !out

let rec collisions (ts : top list) : Diag.t list =
  (* value scopes are checked under the shadow renaming (ref is spelled ref_), as Emit.uv prints them *)
  let check = Mlname.check_collisions ~shadow:(Lazy.force Emit.shadow) in
  let locals =
    List.concat_map
      (function
        | TFn fs ->
            List.concat_map
              (fun (f : fn) ->
                let l, p = Option.get (Emit.site (TFn [ f ])) in
                check (List.map (fun (n, _) -> (n, l, p)) f.params)
                @ List.concat_map check (local_scopes f.body))
              fs
        | TVal { body; _ } -> List.concat_map check (local_scopes body)
        | _ -> [])
      ts
  in
  let values =
    List.concat_map
      (function
        | TFn fs -> List.map (fun (f : fn) -> let l, p = Option.get (Emit.site (TFn [ f ])) in (f.name, l, p)) fs
        | TVal { name; _ } as t -> let l, p = Option.get (Emit.site t) in [ (name, l, p) ]
        | _ -> [])
      ts
  in
  let types =
    List.concat_map (function TType ds -> List.map (fun (d : Ast.tydecl) -> (d.tname.name, d.tname.loc, [])) ds | _ -> []) ts
  in
  let nested =
    List.concat_map (function TModule { body; _ } | TFunctor { body; _ } -> collisions body | _ -> []) ts
  in
  let named f = List.concat_map (fun t -> Option.to_list (f t)) ts in
  let modules = named (function TModule { name; _ } | TModuleApp { name; _ } | TFunctor { name; _ } -> Some (name, Loc.dummy, []) | _ -> None) in
  let sigs = named (function TSig { name; _ } -> Some (name, Loc.dummy, []) | _ -> None) in
  check values @ Mlname.check_collisions types @ Mlname.check_collisions ~dups:true ~spell:Mlname.user_module modules
  @ Mlname.check_collisions ~dups:true sigs @ runtime_named ts @ locals @ nested

(* a module of this scope (a functor's parameters included) emitted under a name the
   runtime library owns ([Mlname.runtime_owned]) is refused at its form: the emitted code below it would reach the
   user's module where it names the runtime's (such as [Nl_rt_mssql.exec] in the query runner a (sql-queries ..) form builds) *)
and runtime_named (ts : top list) : Diag.t list =
  let refuse (span, path) n =
    let ml = Mlname.user_module n in
    if not (Mlname.runtime_owned ml) then None
    else
      Some
        (Diag.make ~code:"emit/module-name-reserved" ~span ~path
           ~fixes:[ hint (sprintf "rename the module %s" n) ]
           (sprintf "module %s is emitted as the OCaml module %s, a name reserved for the nl runtime: rename it" n ml))
  in
  List.concat_map
    (function
      | TModule { name; site; _ } | TModuleApp { name; site; _ } -> Option.to_list (refuse site name)
      | TFunctor { name; params; site; _ } -> List.filter_map (fun n -> refuse site n) (name :: List.map (fun (p, _, _) -> p) params)
      | _ -> [])
    ts

(* Every scope's [_mut] names (Mlname.mut_names), file-wide: nl names map to one spelling. *)
let rec mut_names_of (ts : top list) : string list =
  let scope names = Mlname.mut_names names in
  let names3 l = List.map (fun (n, _, _) -> n) l in
  scope (List.concat_map (function TFn fs -> List.map (fun (f : fn) -> f.name) fs | TVal { name; _ } -> [ name ] | _ -> []) ts)
  @ List.concat_map
      (function
        | TFn fs ->
            List.concat_map (fun (f : fn) -> scope (List.map fst f.params) @ List.concat_map (fun g -> scope (names3 g)) (local_scopes f.body)) fs
        | TVal { body; _ } -> List.concat_map (fun g -> scope (names3 g)) (local_scopes body)
        | TModule { body; _ } | TFunctor { body; _ } -> mut_names_of body
        | _ -> [])
      ts

(* Each child of [e] with the names it binds on top of [e]'s scope. Let and let? bind in
   sequence (each right-hand side sees the earlier binders); a letrec's names are in scope in
   every body. *)
let scoped (e : expr) : (string list * expr) list =
  let plain = List.map (fun x -> ([], x)) in
  let seq binds body =
    let rec go seen = function
      | [] -> [ (seen, body) ]
      | (p, x) :: rest -> (seen, x) :: go (seen @ pat_binders p) rest
    in
    go [] binds
  in
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit -> []
  | Ctor { args; _ } | List args | Tuple args | Do args -> plain args
  | App (x, xs) -> plain (x :: xs)
  | Record (fs, _) -> plain (List.map snd fs)
  | Update (x, fs, _) -> plain (x :: List.map snd fs)
  | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) -> plain [ x ]
  | RuntimeCheck (_, p, k) -> plain [ p; k ]
  | Assert (x, _) | Assume x | Unsafe (x, _) -> plain [ x ]
  | If (a, b, c) -> plain [ a; b; c ]
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> plain [ a; b ]
  | Lambda (ps, b) -> [ (List.map fst ps, b) ]
  | Let (bs, b) -> seq bs b
  | LetQ { binds; body; _ } -> seq (List.map (fun (p, x, _) -> (p, x)) binds) body
  | Parallel { pool; binds; body } ->
      (* the branches see only the outer scope; the names are bound in the body *)
      plain (pool :: List.map snd binds) @ [ (List.map fst binds, body) ]
  | Letrec (fs, b) ->
      let names = List.map (fun (n, _, _, _) -> n) fs in
      List.map (fun (_, ps, _, x) -> (names @ List.map fst ps, x)) fs @ [ (names, b) ]
  | Match (s, cls) ->
      ([], s)
      :: List.concat_map
           (fun (cl : clause) ->
             let bs = pat_binders cl.pat in
             (match cl.guard with Some g -> [ (bs, g) ] | None -> []) @ [ (bs, cl.body) ])
           cls

(* User names referenced unqualified in [e] and not bound inside it. *)
let rec free_names (e : expr) : string list =
  match e.e with
  | Var { ml; path = []; pure; nli; _ } ->
      (* the prelude item exactly when var_text prints it as one *)
      if (not (Emit.user_var ~path:[] ~nli ~pure)) && Emit.is_prelude [] ml pure then [] else [ ml ]
  | _ -> List.concat_map (fun (bs, x) -> List.filter (fun n -> not (List.mem n bs)) (free_names x)) (scoped e)

(* 11 §5 across scopes: an inner binder spelled like a DIFFERENT outer name that its scope
   references captures that reference in OCaml: (fn t1! ..) with (lambda (t1) (t1! t1)) emits
   [t1 t1]. Reported at the binder itself, the outer definition as secondary. An inner binder
   with the same nl name shadows in nl too, and an unreferenced outer name cannot be captured.
   [binders]: every local binder's (name, span, path) (Tast.file); the site of [b] bound by the
   form [at] for its child [x] is the nearest binder atom named [b] inside [at] before [x]. *)
let captures ~(binders : (string * Loc.span * int list) list) (ts : top list) : Diag.t list =
  let muts = mut_names_of ts in
  let ml n = Mlname.user_value ~muts ~shadow:(Lazy.force Emit.shadow) n in
  let bsite (at : expr) (x : expr) b =
    List.fold_left
      (fun best (n, (s : Loc.span), p) ->
        if n = b && s.start.off >= at.loc.start.off && s.stop.off <= at.loc.stop.off && s.start.off < x.loc.start.off
        then match best with Some ((s0 : Loc.span), _) when s0.start.off >= s.start.off -> best | _ -> Some (s, p)
        else best)
      None binders
    |> Option.value ~default:(at.loc, at.path)
  in
  (* a fn's parameters are under child 2 of its form: (fn name params ...) *)
  let param_site (l, p) n =
    let rec prefix a b = match (a, b) with [], _ -> true | x :: a', y :: b' -> x = y && prefix a' b' | _ -> false in
    match List.find_opt (fun (m, _, q) -> m = n && prefix (p @ [ 2 ]) q) binders with
    | Some (_, s, q) -> (s, q)
    | None -> (l, p)
  in
  let report ?(at_site = fun at x b -> bsite at x b) (at : expr) env bs x =
    let fv = List.sort_uniq compare (free_names x) in
    List.concat_map
      (fun b ->
        List.filter_map
          (fun n ->
            if n = b || List.mem n bs || ml n <> ml b then None
            else
              let span0, path0 = Option.value (List.assoc_opt n env) ~default:(Loc.dummy, []) in
              let span, path = at_site at x b in
              Some
                (Diag.make ~code:"emit/name-collision" ~span ~path
                   ~secondary:[ (span0, path0, Printf.sprintf "%s is defined here and also maps to %s" n (ml n)) ]
                   ~fixes:[ { Diag.title = Printf.sprintf "rename %s" b; applicability = Maybe; kind = None; cls = Local; edits = [] } ]
                   (Printf.sprintf "%s and %s both map to the OCaml name %s; %s would capture the reference to %s" n b (ml b) b n)))
          fv)
      (List.sort_uniq compare bs)
  in
  let rec scan env (e : expr) =
    List.concat_map
      (fun (bs, x) ->
        (if bs = [] then [] else report e env bs x)
        @ scan (List.map (fun b -> (b, bsite e x b)) bs @ env) x)
      (scoped e)
  in
  let rec in_scope ts =
    let values =
      List.concat_map
        (function
          | TFn fs -> List.map (fun (f : fn) -> (f.name, Option.get (Emit.site (TFn [ f ])))) fs
          | TVal { name; _ } as t -> [ (name, Option.get (Emit.site t)) ]
          | _ -> [])
        ts
    in
    List.concat_map
      (function
        | TFn fs ->
            List.concat_map
              (fun (f : fn) ->
                let ps = List.map fst f.params in
                let l, p = Option.get (Emit.site (TFn [ f ])) in
                let at = { f.body with loc = l; path = p } in
                let psite n = param_site (l, p) n in
                report ~at_site:(fun _ _ b -> psite b) at values ps f.body
                @ scan (List.map (fun n -> (n, psite n)) ps @ values) f.body)
              fs
        | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> scan values body
        | TModule { body; _ } | TFunctor { body; _ } -> in_scope body
        | _ -> [])
      ts
  in
  (* a let's earlier binder is checked against each later child: report each capture once *)
  List.sort_uniq (fun (a : Diag.t) (b : Diag.t) -> compare (a.primary.path, a.message) (b.primary.path, b.message)) (in_scope ts)

let rec module_names ts =
  List.concat_map
    (function
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> name :: module_names body
      | TModuleApp { name; _ } -> [ name ]
      | _ -> [])
    ts

let rec type_params_of ts =
  List.concat_map
    (function
      | TType ds -> List.map (fun (d : Ast.tydecl) -> (d.tname.name, d.tparams)) ds
      | TModule { body; _ } | TFunctor { body; _ } -> type_params_of body
      | _ -> [])
    ts

(* ---------- ocamlformat ---------- *)

let required_version = "0.28.1"

let run_process args input : (int * string * string, string) result =
  match Unix.open_process_args_full "ocamlformat" (Array.of_list ("ocamlformat" :: args)) (Unix.environment ()) with
  | exception Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
  | (out, inp, err) as p ->
      output_string inp input;
      close_out inp;
      let o = In_channel.input_all out and e = In_channel.input_all err in
      let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> 255 in
      Ok (code, o, e)

let version =
  lazy
    (match run_process [ "--version" ] "" with
    | Ok (0, v, _) -> String.trim v
    | _ -> "none")

(* The first .ocamlformat in [dir] or a directory above it, up to /. *)
let find_ocamlformat_conf dir =
  let abs = try Unix.realpath dir with Unix.Unix_error _ -> if Filename.is_relative dir then Filename.concat (Sys.getcwd ()) dir else dir in
  let rec up d =
    let c = Filename.concat d ".ocamlformat" in
    if Sys.file_exists c then Some c
    else
      let p = Filename.dirname d in
      if p = d then None else up p
  in
  up abs

(* [target]: the path the text will be written to (module mode, 11 §7). When a .ocamlformat governs
   it, ocamlformat formats as that file under the target's own configuration; otherwise nl's pinned
   profile applies. *)
let format ?target ~intf src : (string, string) result =
  let v = Lazy.force version in
  if v <> required_version then Error (sprintf "nl emit: ocamlformat %s required, found %s" required_version v)
  else
    let kind = if intf then "--intf" else "--impl" in
    let args =
      match target with
      | Some t when find_ocamlformat_conf (Filename.dirname t) <> None ->
          [ "--enable-outside-detected-project"; "--name"; t; kind; "-" ]
      | _ ->
          [ "--enable-outside-detected-project"; "--disable-conf-files"; "--profile=default"; "--margin=80"; kind;
            "--name"; (if intf then "x.mli" else "x.ml"); "-" ]
    in
    match run_process args src with
    | Ok (0, o, _) -> Ok o
    | Ok (_, _, e) -> Error (String.trim e)
    | Error e -> Error ("nl emit: cannot run ocamlformat: " ^ e)

(* ---------- libraries, main ---------- *)

(* the (nl name, findlib name) pairs of [Lib_table], both targets' entries *)
let library_table = lazy (List.map (fun (l : Lib_table.lib) -> (l.nl, l.findlib)) (Lazy.force Lib_table.table))

(* [main : (-> R unit)] where R is the target's root: [Eio.env] under ocaml, [Ui.env] under melange *)
let is_main ?(target = !Target.current) (f : fn) =
  let root = match target with Target.Ocaml -> "Eio" | Target.Melange -> "Ui" in
  f.name = "main"
  && (match f.params with
     | [ (_, t) ] -> ( match Ty.repr t with Ty.TCon ({ modpath = [ m ]; name = "env" }, []) -> m = root | _ -> false)
     | _ -> false)
  && Ty.equal f.ret Ty.unit_

let has_main ?target (file : file) = List.exists (function TFn fs -> List.exists (is_main ?target) fs | _ -> false) file.tops

(* bin/main.ml of a project whose file [module_name] defines [main] (11 §3): under ocaml
   [main : (-> Eio.env unit)] run by Eio_main; under melange [main : (-> Ui.env unit)] given the browser's
   root. [target] is required: an optional argument before labelled ones only could not be erased. *)
let main_ml ~target ~module_name =
  match target with
  | Target.Ocaml -> sprintf "let () = Eio_main.run %s.main\n" module_name
  | Target.Melange -> sprintf "let () = %s.main (Nl_rt.Ui.env ())\n" module_name

(* Prelude modules whose OCaml implementation lives in a findlib library other than nl_rt: a file that
   mentions one of them (a value, constructor, type or open) needs the library in src/dune.
   [Eio] items are shims in nl_rt.eio, which depends on eio and eio_main (11 §3). Sql and Mssql are not here:
   their library follows the shims the file reaches ([shim_libs]), as Web's (nl_rt.web) does. *)
let prelude_module_libs : (string * string) list = [ ("Eio", "nl_rt.eio"); ("Yojson", "yojson"); ("Sexp", "sexplib0"); ("Gen", "qcheck-core") ]

(* a value or type whose OCaml name (its shim) starts with one of these
   needs that library; the shared pure half (Nl_rt.Sql: values, rows, the query record, the errors) is in nl_rt,
   so a program reaching only it links neither. An Nl_rt_eio shim reached from another prelude
   module ([Deploy.select]) names nl_rt.eio too, so the link is explicit *)
let shim_libs = [ ("Nl_rt_sql.", "nl_rt.sql"); ("Nl_rt_mssql.", "nl_rt.mssql"); ("Nl_rt_eio.", "nl_rt.eio"); ("Nl_rt_web.", "nl_rt.web"); ("Nl_rt_regex.", "nl_rt.regex"); ("Nl_rt_https.", "nl_rt.https") ]

let shim_lib s = Option.map snd (List.find_opt (fun (p, _) -> String.starts_with ~prefix:p s) shim_libs)

(* [rows]: with each reached typed catch row's table libraries (false: without, for [catch_row_libs]) *)
let prelude_module_uses ?(target = !Target.current) ?(rows = true) (file : file) : string list =
  let defined = List.filter_map (function TModule { name; _ } | TFunctor { name; _ } -> Some name | _ -> None) file.tops in
  let found = ref [] in
  let add l = if not (List.mem l !found) then found := l :: !found in
  let seg m = if List.mem m defined then () else match List.assoc_opt m prelude_module_libs with Some l -> add l | None -> () in
  let seg_lib m l = if not (List.mem m defined) then add l in
  let path = function m :: _ -> seg m | [] -> () in
  let ec = { Emit.empty_ctx with user_mods = defined; import_shims = Emit.import_shims file.imports } in
  let shim s = Option.iter add (shim_lib s) in
  let type_path p = Option.iter shim (Emit.type_shim ec p) in
  (* Req.json lives in Nl_rt.Req_json, which needs yojson; every Req.json item mentions the type *)
  let req_json mods n =
    if target = Target.Ocaml && mods = [ "Req" ] && List.mem n [ "json"; "json-view" ] then seg_lib "Req" "yojson"
  in
  let rec ty t =
    match Ty.repr t with
    | Ty.TVar _ -> ()
    | TCon (p, a) -> path p.modpath; type_path p; req_json p.modpath p.name; List.iter ty a
    | TTuple a -> List.iter ty a
    | TArrow (_, a, b) -> ty a; ty b
    | TRow r -> List.iter (fun (_, p) -> Option.iter ty p) (Ty.view_row r).tags
  in
  let rec aty (t : Ast.ty) =
    match t with
    | Ast.TName (p, n, a) -> path p; type_path { Ty.modpath = p; name = n }; req_json p n; List.iter aty a
    | TTuple a -> List.iter aty a
    | TArrow (a, r) -> List.iter (fun (_, x) -> aty x) a; aty r
    | TRefine (_, t, _) | TSendable t -> aty t
    | TResult (t, RowType e) -> aty t; aty e
    | TResult (t, Row tags) -> aty t; List.iter (fun (_, ts) -> List.iter aty ts) tags
    | TVar _ -> ()
  in
  (* a reached value with a typed catch row needs each table tag's library (Eio's is
     nl_rt.eio, the library table's mapping); a path tag's library is the user's (require ..) *)
  let catch_row (vi : Env.value_info) =
    match Env.catch_kind vi with
    | Some (`Row specs) when rows && target = Target.Ocaml ->
        List.iter
          (fun (t, p, _) ->
            match (p, Catch_table.find t) with
            | None, Some { library = Some l; _ } -> add (if l = "eio" then "nl_rt.eio" else l)
            | _ -> ())
          specs
    | _ -> ()
  in
  let rec expr (e : expr) =
    ty e.ty;
    (match e.e with
     | Var { path = p; ml; nli; _ } -> path p; shim ml; Option.iter catch_row nli
     | Ctor { path = p; _ } -> path p
     | _ -> ());
    List.iter (fun (_, x) -> expr x) (scoped e)
  in
  let tydef = function
    | Ast.Variant (cs, _) -> List.iter (fun (_, ts) -> List.iter aty ts) cs
    | Record fs -> List.iter (fun (f : Ast.field) -> aty f.fty) fs
    | Alias t -> aty t
    | Gadt gs -> List.iter (fun (g : Ast.gctor) -> List.iter (fun (_, t) -> aty t) g.gargs; aty g.gresult) gs
  in
  let rec top = function
    | TFn fs -> List.iter (fun (f : fn) -> List.iter (fun (_, t) -> ty t) f.params; ty f.ret; expr f.body; List.iter (fun (_, p) -> expr p) f.contracts) fs
    | TVal { ty = t; body; _ } -> ty t; expr body
    | TType ds -> List.iter (fun (d : Ast.tydecl) -> tydef d.tdef) ds
    | TModule { body; _ } | TFunctor { body; _ } -> List.iter top body
    | TOpen (p, _) -> path p
    | TTest (_, e) | TTestIo (_, e) -> expr e
    | TProperty { binds = gens; body = e; _ } -> List.iter (fun (_, g) -> expr g) gens; expr e
    | TMeasure f -> top (TFn [ f ])
    | TPred _ | TQualifier _ | TInvariant _ -> ()
    | TModuleApp _ | TSig _ -> ()
  in
  List.iter top file.tops;
  !found

(* the libraries the file needs only because of a reached typed catch row *)
let catch_row_libs ?(target = !Target.current) (file : file) : string list =
  let other = prelude_module_uses ~target ~rows:false file in
  List.filter (fun l -> not (List.mem l other)) (prelude_module_uses ~target file)

(* The findlib libraries of the file's (require ..) items (11 §5); under ocaml [eio_main] is added for
   [main] and test-io (melange has no eio_main: its main is given [Nl_rt.Ui.env ()], its tests are dropped). *)
let findlib_requires ?(target = !Target.current) (file : file) : (string list, Diag.t list) result =
  let tbl = Lazy.force library_table in
  let has_test_io = List.exists (function TTestIo _ -> true | _ -> false) file.tops in
  let names = file.requires @ if target = Target.Ocaml && (has_main ~target file || has_test_io) then [ "eio_main" ] else [] in
  let found, missing = List.partition (fun n -> List.mem_assoc n tbl) names in
  if missing <> [] then
    Error
      (List.map
         (fun n ->
           let span, path = Option.value (List.assoc_opt n file.require_sites) ~default:(Loc.dummy, []) in
           Diag.make ~code:"emit/unknown-library" ~span ~path
             ~fixes:
               [ hint ("require one of: "
                       ^ concat " "
                           (List.filter_map
                              (fun (l : Lib_table.lib) -> match l.only with Some t when t <> target -> None | _ -> Some l.nl)
                              (Lazy.force Lib_table.table))) ]
             (sprintf "library %s is not in the prelude's library table" n))
         missing)
  else Ok (List.sort_uniq String.compare (List.map (fun n -> List.assoc n tbl) found @ prelude_module_uses ~target file))

(* ---------- files ---------- *)

let keyword = function
  | TFn fs -> List.mapi (fun i (f : fn) -> ((if i = 0 then "let" else "and"), Some (fst (Option.get (Emit.site (TFn [ f ])))))) fs
  | (TVal _ | TType _) as t -> [ ((match t with TType _ -> "type" | _ -> "let"), Option.map fst (Emit.site t)) ]
  | TModule _ | TModuleApp _ | TFunctor _ | TSig _ -> [ ("module", None) ]
  | TOpen _ -> [ ("open", None) ]
  | TTest _ -> [ ("let", None) ] (* let () = Nl_rt.Test.add_unit .. *)
  | TTestIo _ | TProperty _ -> [ (("let", None)) ]
  | TMeasure f -> [ ("let", Some (fst (Option.get (Emit.site (TMeasure f))))) ]
  | TPred _ | TQualifier _ | TInvariant _ -> []

(* Each top-level definition's nl span -> (line, col) of its first token in the formatted text.
   [from_line]: the first line (0-based) searched; module mode starts after the inlined [module Nl_rt]. *)
let source_map ?(from_line = 0) (ts : top list) (ml : string) =
  let lines = Array.of_list (String.split_on_char '\n' ml) in
  let starts kw l = l = kw || String.starts_with ~prefix:(kw ^ " ") l in
  let pos = ref from_line in
  List.concat_map
    (fun (kw, span) ->
      let rec find i = if i >= Array.length lines then None else if starts kw lines.(i) then Some i else find (i + 1) in
      match find !pos with
      | Some i ->
          pos := i + 1;
          Option.to_list (Option.map (fun s -> (s, (i + 1, 1))) span)
      | None -> [])
    (List.concat_map keyword ts)

(* the .mli declares no inner modules, so a file signature that mentions a type of one of
   the file's modules would not compile; it is refused. Signature items carry no span; [file] reports at
   the file signature form. *)
let inner_modules_in_sig (ec : Emit.ectx) items =
  let fail m = raise (Emit.Unsupported (sprintf "file signature mentions inner module %s; this is not supported" m, Loc.dummy, [])) in
  let rec ty t =
    match Ty.repr t with
    | Ty.TCon ({ modpath = m :: _; _ }, _) when List.mem m ec.user_mods -> fail m
    | TCon (_, a) | TTuple a -> List.iter ty a
    | TArrow (_, a, b) -> ty a; ty b
    | TRow r -> List.iter (fun (_, p) -> Option.iter ty p) (Ty.view_row r).tags
    | TVar _ -> ()
  in
  let rec aty (t : Ast.ty) =
    match t with
    | Ast.TName (m :: _, _, _) when List.mem m ec.user_mods -> fail m
    | TName (_, _, a) | TTuple a -> List.iter aty a
    | TArrow (a, r) -> List.iter (fun (_, x) -> aty x) a; aty r
    | TRefine (_, t, _) | TSendable t -> aty t
    | TResult (t, RowType e) -> aty t; aty e
    | TResult (t, Row tags) -> aty t; List.iter (fun (_, ts) -> List.iter aty ts) tags
    | TVar _ -> ()
  in
  List.iter
    (function
      | SigVal (_, (s : Ty.scheme), _) -> ty s.body
      | SigType (_, _, Some (Ast.Variant (cs, _)), _, _) -> List.iter (fun (_, ts) -> List.iter aty ts) cs
      | SigType (_, _, Some (Record fs), _, _) -> List.iter (fun (fl : Ast.field) -> aty fl.fty) fs
      | SigType (_, _, Some (Alias t), _, _) -> aty t
      | SigType _ -> ()
      | SigMeasure (_, s, _, _) -> ty s.body
      | SigInvariant _ -> ())
    items

(* 11 §5: module names a file may not take. [nl test] links every file into one wrapped library
   and [Nl_rt] is referenced by all emitted code, so a file module spelled like an OCaml Stdlib
   module (the [stdlib__*.cmi] of OCaml 5.2) or a runtime/library module the emitted code uses
   would shadow it for its siblings (or alias itself). *)
let reserved_module_names =
  [ "Stdlib"; "Std_exit"; "Arg"; "Array"; "ArrayLabels"; "Atomic"; "Bigarray"; "Bool"; "Buffer"; "Bytes"; "BytesLabels";
    "Callback"; "Char"; "Complex"; "Condition"; "Digest"; "Domain"; "Dynarray"; "Effect"; "Either"; "Ephemeron";
    "Filename"; "Float"; "Format"; "Fun"; "Gc"; "Hashtbl"; "In_channel"; "Int32"; "Int64"; "Int"; "Lazy"; "Lexing";
    "List"; "ListLabels"; "Map"; "Marshal"; "MoreLabels"; "Mutex"; "Nativeint"; "Obj"; "Oo"; "Option"; "Out_channel";
    "Parsing"; "Printexc"; "Printf"; "Queue"; "Random"; "Result"; "Scanf"; "Semaphore"; "Seq"; "Set"; "Stack";
    "StdLabels"; "String"; "StringLabels"; "Sys"; "Type"; "Uchar"; "Unit"; "Weak"; "Unix";
    "Nl_rt"; "Nl_rt_eio"; "Nl_test_lib"; "Yojson"; "Sexplib0"; "QCheck2"; "Eio"; "Eio_main"; "Eio_unix"; "Ui";
    (* re and the regex runtime; Regex itself is not reserved, as Web and Sql are not *)
    "Re"; "Nl_rt_regex";
    (* nl_rt.https is (wrapped false), so its runtime module and its copy of the origin grammar are global *)
    "Nl_rt_https"; "Https_origin";
    (* nl_rt.tls and nl_rt.web are (wrapped false) too, and every Https program links both *)
    "Nl_rt_tls"; "Nl_rt_web" ]

(* a melange project links nl_rt.mel, which is (wrapped false), so its modules and melange's own
   library modules are global names there *)
let melange_reserved_module_names =
  [ "Nl_rt_core"; "Nl_rt_boundary"; "Nl_rt_req_json"; "Nl_rt_browser_dom"; "Nl_rt_browser_env"; "Js"; "Dom"; "Belt" ]

(* every module of the melange runtime, global in a melange project (melange.js exposes
   [Curry], [Caml] and the [Caml_] modules unwrapped): the capitalised basename of every .cmj in
   [melc -where] (melange 5.1.0-52); a [mel:] test recomputes it from the installed tree, so an upgrade that
   adds one fails there *)
let melange_runtime_module_names =
  [ "Caml"; "Caml_array"; "Caml_array_extern"; "Caml_bytes"; "Caml_exceptions"; "Caml_external_polyfill";
    "Caml_float"; "Caml_float_extern"; "Caml_format"; "Caml_gc"; "Caml_hash"; "Caml_hash_primitive"; "Caml_int32";
    "Caml_int32_extern"; "Caml_int64"; "Caml_int64_extern"; "CamlinternalAtomic"; "CamlinternalFormat";
    "CamlinternalFormatBasics"; "CamlinternalLazy"; "CamlinternalMod"; "CamlinternalOO"; "Caml_io";
    "Caml_js_exceptions"; "Caml_lexer"; "Caml_md5"; "Caml_module"; "Caml_nativeint_extern"; "Caml_obj"; "Caml_oo";
    "Caml_oo_curry"; "Caml_option"; "Caml_parser"; "Caml_splice_call"; "Caml_string"; "Caml_string_extern";
    "Caml_sys"; "Caml_undefined_extern"; "Curry"; "Js"; "Js__Js_array"; "Js__Js_bigint"; "Js__Js_blob";
    "Js__Js_console"; "Js__Js_date"; "Js__Js_dict"; "Js__Js_exn"; "Js__Js_fetch"; "Js__Js_file"; "Js__Js_float";
    "Js__Js_formData"; "Js__Js_global"; "Js__Js_int"; "Js__Js_iterator"; "Js__Js_json"; "Js__Js_map";
    "Js__Js_mapper_runtime"; "Js__Js_math"; "Js__Js_null"; "Js__Js_nullable"; "Js__Js_obj"; "Js__Js_OO";
    "Js__Js_promise"; "Js__Js_re"; "Js__Js_readableStream"; "Js__Js_set"; "Js__Js_string"; "Js__Js_typed_array";
    "Js__Js_types"; "Js__Js_undefined"; "Js__Js_weakmap"; "Js__Js_weakset"; "Js__Js_writableStream"; "Stdlib";
    "Stdlib__Arg"; "Stdlib__Array"; "Stdlib__ArrayLabels"; "Stdlib__Atomic"; "Stdlib__Bool"; "Stdlib__Buffer";
    "Stdlib__Bytes"; "Stdlib__BytesLabels"; "Stdlib__Callback"; "Stdlib__Char"; "Stdlib__Complex"; "Stdlib__Digest";
    "Stdlib__Domain"; "Stdlib__Dynarray"; "Stdlib__Either"; "Stdlib__Ephemeron"; "Stdlib__Filename"; "Stdlib__Float";
    "Stdlib__Format"; "Stdlib__Fun"; "Stdlib__Gc"; "Stdlib__Hashtbl"; "Stdlib__In_channel"; "Stdlib__Int";
    "Stdlib__Int32"; "Stdlib__Int64"; "Stdlib__Lazy"; "Stdlib__Lexing"; "Stdlib__List"; "Stdlib__ListLabels";
    "Stdlib__Map"; "Stdlib__Marshal"; "Stdlib__MoreLabels"; "Stdlib__Mutex"; "Stdlib__Obj"; "Stdlib__Oo";
    "Stdlib__Option"; "Stdlib__Out_channel"; "Stdlib__Parsing"; "Stdlib__Printexc"; "Stdlib__Printf"; "Stdlib__Queue";
    "Stdlib__Random"; "Stdlib__Result"; "Stdlib__Scanf"; "Stdlib__Seq"; "Stdlib__Set"; "Stdlib__Stack";
    "Stdlib__Std_exit"; "Stdlib__StdLabels"; "Stdlib__String"; "Stdlib__StringLabels"; "Stdlib__Sys"; "Stdlib__Type";
    "Stdlib__Uchar"; "Stdlib__Unit"; "Stdlib__Weak" ]

let module_name_reserved ?(target = !Target.current) ~file module_name =
  let reserved = reserved_module_names @ match target with Target.Melange -> melange_reserved_module_names @ melange_runtime_module_names | Target.Ocaml -> [] in
  (* every Nl_rt_* is the runtime's (nl_rt.mssql, nl_rt.sql, nl_rt.tds .. are unwrapped), listed or not *)
  if not (List.mem module_name reserved || Mlname.runtime_owned module_name) then None
  else
    let span = { Loc.dummy with file } in
    Some
      (Diag.make ~code:"emit/module-name-reserved" ~span ~path:[]
         ~fixes:[ hint "rename the file" ]
         (sprintf "module name `%s` collides with an OCaml library module; rename the file" module_name))

let ocaml_error msg = Diag.make ~code:"emit/ocaml-error" ~span:Loc.dummy ~path:[] ~fixes:[ hint "report the nl emitter bug" ] msg

(* ---------- module mode (11 §5) ---------- *)

(* module mode first drops test, test-io and property forms, also inside module and functor bodies *)
let rec drop_tests (ts : top list) : top list =
  List.filter_map
    (function
      | TTest _ | TTestIo _ | TProperty _ -> None
      | TModule m -> Some (TModule { m with body = drop_tests m.body })
      | TFunctor m -> Some (TFunctor { m with body = drop_tests m.body })
      | t -> Some t)
    ts

(* the file-level site: a span with no position in [path] (the .nl file), else in the file the tops
   come from *)
let file_site ?path (f : file) : Loc.span * int list =
  let named (s : Loc.span) = if s.file <> "" && s.file <> Loc.dummy.file then Some s.file else None in
  let file =
    (match path with Some p -> Some p | None -> List.find_map (fun t -> Option.bind (Emit.site t) (fun (s, _) -> named s)) f.tops)
    |> (function Some x -> Some x | None -> Option.bind f.sig_site (fun (s, _) -> named s))
    |> (function Some x -> Some x | None -> List.find_map (fun (_, (s, _)) -> named s) f.require_sites)
    |> Option.value ~default:(String.uncapitalize_ascii f.module_name ^ ".nl")
  in
  ({ Loc.dummy with file }, [])

let main_site ~target (f : file) =
  List.find_map (function TFn fs -> List.find_map (fun g -> if is_main ~target g then Emit.site (TFn [ g ]) else None) fs | _ -> None) f.tops

let module_main (span, path) =
  Diag.make ~code:"emit/module-main" ~span ~path ~fixes:[ hint "drop --module, or move main to a file emitted with --out" ]
    "a module emitted with `--module` cannot define `main`; drop `--module` or move `main`"

(* a symbol the inline tables hold: an entry's, or a constructor of a definition (Nl_rt_eio.Missing) *)
let in_table sym = Rt_inline.entries_of Rt_inline_eio.all sym <> []
let symbol_prefix_libs = shim_libs

let lib_of_symbol sym =
  match List.find_opt (fun (p, _) -> String.starts_with ~prefix:p sym) symbol_prefix_libs with Some (_, l) -> l | None -> "nl_rt"

(* Module mode's libraries: the findlib library of each emitted dotted
   reference, by its first segment. Nl_rt_eio is inlined, so it needs only eio and eio_posix, whose confined open
   [Path.open-in] uses under either backend. *)
let symbol_libs = [ ("Nl_rt_eio", "eio"); ("Eio_posix", "eio_posix"); ("Nl_rt_sql", "nl_rt.sql"); ("Nl_rt_mssql", "nl_rt.mssql"); ("Nl_rt_web", "nl_rt.web"); ("Eio", "eio"); ("Eio_unix", "eio.unix"); ("Unix", "unix"); ("Str", "str"); ("Re", "re"); ("Nl_rt_regex", "nl_rt.regex"); ("Nl_rt_https", "nl_rt.https") ]

let libraries_of_symbols syms =
  List.sort_uniq String.compare
    (List.filter_map
       (fun s -> match String.index_opt s '.' with Some i -> List.assoc_opt (String.sub s 0 i) symbol_libs | None -> None)
       syms)

(* the dotted references of OCaml text: each maximal [A-Za-z0-9_'.] run that starts with a capital not
   preceded by an identifier character or a dot and contains a dot, trailing dots trimmed. String
   literals ("..", {|..|}), the char literals '"' and '\"', and comments (nested) are skipped. *)
let dotted_refs s =
  let n = String.length s in
  let at i p = i + String.length p <= n && String.sub s i (String.length p) = p in
  let rec run j = if j < n && (Rt_inline.is_ident_char s.[j] || s.[j] = '.') then run (j + 1) else j in
  let rec trim j i = if j > i && s.[j - 1] = '.' then trim (j - 1) i else j in
  (* the index after the string literal whose opening quote is at [i] *)
  let rec string_end i = if i >= n then n else match s.[i] with '\\' -> string_end (i + 2) | '"' -> i + 1 | _ -> string_end (i + 1) in
  let rec quoted_end i = if i >= n then n else if at i "|}" then i + 2 else quoted_end (i + 1) in
  let rec comment_end depth i =
    if i >= n then n
    else if at i "(*" then comment_end (depth + 1) (i + 2)
    else if at i "*)" then if depth = 1 then i + 2 else comment_end (depth - 1) (i + 2)
    else comment_end depth (i + 1)
  in
  let rec go i acc =
    if i >= n then acc
    else if s.[i] = '"' then go (string_end (i + 1)) acc
    else if at i "{|" then go (quoted_end (i + 2)) acc
    else if at i "(*" then go (comment_end 1 (i + 2)) acc
    else if at i "'\"'" then go (i + 3) acc
    else if at i "'\\\"'" then go (i + 4) acc
    else if (match s.[i] with 'A' .. 'Z' -> true | _ -> false) && (i = 0 || not (Rt_inline.is_ident_char s.[i - 1] || s.[i - 1] = '.')) then
      let j = run i in
      let r = String.sub s i (trim j i - i) in
      go j (if String.contains r '.' then r :: acc else acc)
    else go (i + 1) acc
  in
  List.sort_uniq String.compare (go 0 [])

(* emit/runtime-needed for each findlib library the file needs, at its (require ..) form or the file *)
let libraries_needed ?path (f : file) libs =
  let tbl = Lazy.force library_table in
  let site lib =
    match List.find_map (fun (n, s) -> if List.assoc_opt n tbl = Some lib then Some s else None) f.require_sites with
    | Some s -> s
    | None -> file_site ?path f
  in
  let name = Filename.basename (fst (file_site ?path f)).file in
  List.map
    (fun lib ->
      let span, path = site lib in
      Diag.make ~code:"emit/runtime-needed" ~span ~path ~fixes:[ hint "pass --allow-runtime and add the library to the target" ]
        (sprintf "`%s` needs the library `%s`, which module mode cannot inline; pass `--allow-runtime` and add `%s` to the target's libraries"
           name lib lib))
    libs

(* The top-level definition a symbol of [t]'s text is attributed to: its nl name and site; in a fn
   group, the first fn whose own text references it; the file's module name for any other top. *)
let definition_of ec (f : file) (t : top) sym =
  let default = Option.value (Emit.site t) ~default:(Loc.dummy, []) in
  match t with
  | TFn (f0 :: _ as fs) -> (
      match List.find_opt (fun g -> List.mem sym (Rt_inline.symbols_of_text (Emit.fn_text ec ~kw:"let" g))) fs with
      | Some g -> (g.name, Option.value (Emit.site (TFn [ g ])) ~default)
      | None -> (f0.name, default))
  | TMeasure g -> (g.name, default)
  | TVal { name; _ } -> (name, default)
  | TType ((d : Ast.tydecl) :: _) -> (d.tname.name, default)
  | TModule { name; _ } | TModuleApp { name; _ } | TFunctor { name; _ } | TSig { name; _ } -> (name, default)
  | TOpen (p, _) -> (concat "." p, default)
  | _ -> (f.module_name, default)

let symbol_needed (name, (span, path)) sym =
  Diag.make ~code:"emit/runtime-needed" ~span ~path ~fixes:[ hint "rewrite without it, or pass --allow-runtime" ]
    (sprintf "`%s` needs `%s`, which module mode cannot inline; pass `--allow-runtime` and add `%s` to the target's libraries" name sym
       (lib_of_symbol sym))

(* the line after the inlined [module Nl_rt = struct .. end] and [module Nl_rt_eio = struct .. end] of
   formatted text, if any *)
let after_inlined ml =
  let lines = Array.of_list (String.split_on_char '\n' ml) in
  let rec find p i = if i >= Array.length lines then None else if p lines.(i) then Some i else find p (i + 1) in
  let after head = Option.bind (find (fun l -> l = head) 0) (fun i -> Option.map (fun j -> j + 1) (find (fun l -> l = "end") (i + 1))) in
  match List.filter_map after [ "module Nl_rt = struct"; "module Nl_rt_eio = struct" ] with
  | [] -> None
  | ls -> Some (List.fold_left max 0 ls)

(* the inlined runtime types the .mli cannot name (the module's own inlined Guard.t, the Nl_rt_eio
   definitions and the Nl_rt records and variants), by shim: the nl spelling, the message's advice and
   the fix hint *)
let signature_forbidden =
  [ ("Nl_rt.Guard.t", "(mutex T)", "keep the lock inside the module", "keep the mutex in a module-level value the signature does not export");
    ( "Nl_rt.Outcome.t",
      "Outcome.t",
      "match it inside the module",
      "match it inside the module and export a type of the module instead" );
    (* the inlined time types that are not an int; under --allow-runtime the .mli names nl_rt's *)
    ("Nl_rt.Time.tz", "Tz.t", "keep the zone inside the module", "export the zone's name (Tz.name) instead");
    ("Nl_rt.Time.datetime", "Datetime.t", "keep the view inside the module", "export the Instant.t (and the zone name) instead");
    ("Nl_rt.Time.resolved", "Datetime.resolved", "match it inside the module", "match it inside the module and export an Instant.t instead");
    ("Nl_rt.Time.weekday", "Date.weekday", "match it inside the module", "match it inside the module and export a type of the module instead");
    (* the inlined deploy records and variants *)
    ("Nl_rt.Deploy.settings", "Deploy.settings", "keep the settings inside the module", "export the fields the caller needs (Deploy.host, Deploy.port) instead");
    ("Nl_rt.Deploy.table", "Deploy.table", "keep the table inside the module", "select inside the module and export a type of the module instead");
    ("Nl_rt.Deploy.selected", "Deploy.selected", "match it inside the module", "match it inside the module and export Deploy.name-of's string instead");
    ("Nl_rt.Deploy.error", "Deploy.error", "match it inside the module", "match it inside the module and export a type of the module instead");
    (* the inlined route codec records *)
    ("Nl_rt.Route_core.params", "Route.params", "keep the codec inside the module", "keep the codec inside the module and export the record type instead");
    ("Nl_rt.Route_core.param", "Route.param", "keep the codec inside the module", "keep the codec inside the module and export the variant type instead");
    ("Nl_rt.Route_core.field", "Route.field", "keep the codec inside the module", "keep the codec inside the module and export the record type instead");
    (* the inlined state, cell and quota types; under --allow-runtime the .mli names nl_rt's *)
    ("Nl_rt.Bounded.Cache.t", "Bounded.Cache.t", "keep the cache inside the module", "keep the cache in a module-level value the signature does not export");
    ("Nl_rt.Bounded.Queue.t", "Bounded.Queue.t", "keep the queue inside the module", "keep the queue in a module-level value the signature does not export");
    ("Nl_rt.Bounded.policy", "Bounded.policy", "choose it inside the module", "choose the policy inside the module and export a type of the module instead");
    ("Nl_rt.Bounded.added", "Bounded.added", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt.Bounded.pushed", "Bounded.pushed", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt.Quota.t", "Quota.t", "keep the quota inside the module", "keep the quota in a module-level value the signature does not export");
    ("Nl_rt.Quota.spent", "Quota.spent", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt.Lazy_cell.t", "Lazy.t", "keep the cell inside the module", "keep the cell in a module-level value and export the forced value instead");
    ( "Nl_rt_eio.failure",
      "Process.failure",
      "match it inside the module",
      "match it inside the module and export a type of the module instead" );
    (* the other Nl_rt_eio definitions; refused with or without --allow-runtime *)
    ("Nl_rt_eio.read_error", "Eio.Path.read-error", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt_eio.fs_error", "Eio.Path.fs-error", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt_eio.kind", "Eio.Path.kind", "match it inside the module", "match it inside the module and export a type of the module instead");
    ("Nl_rt_eio.stream", "Stream.t", "keep the stream inside the module", "keep the stream in a module-level value the signature does not export");
    ("Nl_rt_eio.flight", "Eio.Flight.t", "keep the flight inside the module", "keep the flight in a module-level value and export a function that runs it instead");
    ("Nl_rt_eio.disk", "Eio.Disk.t", "keep the cache inside the module", "keep the disk cache in a module-level value and export a function that reads it instead") ]

(* the inlined Nl_rt_eio definitions no prelude type spells, so no sig can name them;
   the enumeration test accepts them without a [signature_forbidden] row *)
let signature_exempt = [ "Nl_rt_eio.flight_state"; "Nl_rt_eio.disk_entry"; "Nl_rt_eio.disk_state" ]

(* each visible sig item (and macro-internal value, which the .mli lists too) whose type mentions a
   [signature_forbidden] type is emit/runtime-needed, at the item (a sig type, which carries no site,
   at the sig form); under [allow_runtime] Nl_rt is the library, so only the Nl_rt_eio ones are *)
let forbidden_in_sig ec (f : file) ~allow_runtime sig_site =
  let table = List.filter (fun (shim, _, _, _) -> not (allow_runtime && String.starts_with ~prefix:"Nl_rt." shim)) signature_forbidden in
  let of_path (p : Ty.path) =
    let shim = match (p.modpath, p.name) with [], "mutex" -> Some "Nl_rt.Guard.t" | _ -> Emit.type_shim ec p in
    Option.bind shim (fun s -> List.find_opt (fun (s', _, _, _) -> s' = s) table)
  in
  let first f l = List.find_map f l in
  let rec ty t =
    match Ty.repr t with
    | Ty.TCon (p, a) -> ( match of_path p with Some x -> Some x | None -> first ty a)
    | TTuple a -> first ty a
    | TArrow (_, a, b) -> ( match ty a with Some x -> Some x | None -> ty b)
    | TRow r -> first (fun (_, p) -> Option.bind p ty) (Ty.view_row r).tags
    | TVar _ -> None
  in
  let rec aty (t : Ast.ty) =
    match t with
    | Ast.TName (p, n, a) -> ( match of_path { Ty.modpath = p; name = n } with Some x -> Some x | None -> first aty a)
    | TTuple a -> first aty a
    | TArrow (a, r) -> ( match first (fun (_, x) -> aty x) a with Some x -> Some x | None -> aty r)
    | TRefine (_, t, _) | TSendable t -> aty t
    | TResult (t, RowType e) -> first aty [ t; e ]
    | TResult (t, Row tags) -> first aty (t :: List.concat_map snd tags)
    | TVar _ -> None
  in
  let tydef = function
    | Ast.Variant (cs, _) -> first (fun (_, ts) -> first aty ts) cs
    | Record fs -> first (fun (fl : Ast.field) -> aty fl.fty) fs
    | Alias t -> aty t
    | Gadt gs -> first (fun (g : Ast.gctor) -> first aty (List.map snd g.gargs @ [ g.gresult ])) gs
  in
  let at (site : Loc.span * int list) = if fst site = Loc.dummy then sig_site else site in
  let diag (span, path) (_, nl, advice, fix) =
    Diag.make ~code:"emit/runtime-needed" ~span ~path ~fixes:[ hint fix ]
      (sprintf "`%s` cannot appear in the signature of an emitted module; %s" nl advice)
  in
  let items = match f.file_sig with Some items -> visible_sig items | None -> [] in
  let shown = List.filter_map (function SigVal (n, _, _) -> Some n | _ -> None) items in
  List.filter_map
    (function
      | SigVal (_, (s : Ty.scheme), w) -> Option.map (diag (at w.wsite)) (ty s.body)
      | SigType (_, _, Some d, _, _) -> Option.map (diag sig_site) (tydef d)
      | _ -> None)
    items
  @ List.filter_map
      (fun (p, n, (s : Ty.scheme)) ->
        if f.file_sig <> None && p = [] && not (List.mem n shown) then Option.map (diag sig_site) (ty s.body) else None)
      ec.Emit.macro_internal

(* without [allow_runtime], an import whose val or type definition mentions
   [Outcome.t] is emit/runtime-needed at the import form: module mode inlines a module-private
   [Nl_rt.Outcome.t] that the .nli's OCaml implementation cannot name (one per import, the first item).
   The same holds for the inlined time types that are not an int ([Tz.t], [Datetime.t],
   [Datetime.resolved], [Date.weekday]). *)
let inlined_import_types =
  [ (([ "Outcome" ], "t"), "Nl_rt.Outcome.t"); (([ "Tz" ], "t"), "Nl_rt.Time.tz"); (([ "Datetime" ], "t"), "Nl_rt.Time.datetime");
    (([ "Datetime" ], "resolved"), "Nl_rt.Time.resolved"); (([ "Date" ], "weekday"), "Nl_rt.Time.weekday");
    (([ "Deploy" ], "settings"), "Nl_rt.Deploy.settings"); (([ "Deploy" ], "table"), "Nl_rt.Deploy.table");
    (([ "Deploy" ], "selected"), "Nl_rt.Deploy.selected"); (([ "Deploy" ], "error"), "Nl_rt.Deploy.error");
    (([ "Route" ], "params"), "Nl_rt.Route_core.params"); (([ "Route" ], "param"), "Nl_rt.Route_core.param");
    (([ "Route" ], "field"), "Nl_rt.Route_core.field") ]

let inlined_type_imports (f : file) ~allow_runtime =
  if allow_runtime then []
  else
    let first g l = List.find_map g l in
    let rec aty (t : Ast.ty) =
      match t with
      | Ast.TName (p, n, _) when List.mem_assoc (p, n) inlined_import_types -> Some (String.concat "." (p @ [ n ]), List.assoc (p, n) inlined_import_types)
      | TName (_, _, a) | TTuple a -> first aty a
      | TArrow (a, r) -> ( match first (fun (_, x) -> aty x) a with Some x -> Some x | None -> aty r)
      | TRefine (_, t, _) | TSendable t -> aty t
      | TResult (t, RowType e) -> first aty [ t; e ]
      | TResult (t, Row tags) -> first aty (t :: List.concat_map snd tags)
      | TVar _ -> None
    in
    let tydef = function
      | Ast.Variant (cs, _) -> first (fun (_, ts) -> first aty ts) cs
      | Record fs -> first (fun (fl : Ast.field) -> aty fl.fty) fs
      | Alias t -> aty t
      | Gadt gs -> first (fun (g : Ast.gctor) -> first aty (List.map snd g.gargs @ [ g.gresult ])) gs
    in
    List.filter_map
      (fun (i : import) ->
        let item = function
          | Nli.NVal { name; ty; _ } -> Option.map (fun t -> (name, t)) (aty ty)
          | Nli.NType { name; def = Some d; _ } -> Option.map (fun t -> (name, t)) (tydef d)
          | _ -> None
        in
        Option.map
          (fun (n, (t, shim)) ->
            Diag.make ~code:"emit/runtime-needed" ~span:(fst i.isite) ~path:(snd i.isite)
              ~fixes:[ hint (sprintf "pass --allow-runtime, so that %s is nl_rt's %s, and add nl_rt to the target" t shim) ]
              (sprintf "`%s.%s` mentions `%s`, which module mode inlines; the .nli's OCaml cannot name it"
                 (Nli.clip 30 i.imodule) (Nli.clip 30 n) t))
          (List.find_map item i.iitems))
      f.imports

(* emit/runtime-used under --allow-runtime: the Nl_rt items the emitted text references (by their
   first segment: a submodule such as Par, or a value) stay in the nl_rt library *)
let runtime_used ?path (f : file) syms =
  let parts = List.sort_uniq String.compare (List.map (fun s -> match String.split_on_char '.' s with _ :: p :: _ -> p | _ -> s) syms) in
  let span, spath = file_site ?path f in
  Diag.make ~code:"emit/runtime-used" ~span ~path:spath
    (sprintf "`%s` uses the nl runtime library `nl_rt` (%s); add it to the target" (Filename.basename span.file) (concat ", " parts))

(* Module mode's freestanding rule (11 §5) on the printed tops [parts] and the .mli text: the runtime symbols they
   reference; unless [allow_runtime], each outside the inline tables is emit/runtime-needed; so is a
   [signature_forbidden] type in the signature (an Nl_rt_eio one under [allow_runtime] too); the rest
   are inlined at the head of the body, [module Nl_rt] then [module Nl_rt_eio]; with it, Nl_rt stays the nl_rt library (one emit/runtime-used names what the
   text uses of it) and only Nl_rt_eio is inlined. [libs]: the (require ..) libraries to link.
   [src] is the body, [parts] joined. [Ok (body, runtime, warnings, links, target path without extension)]. *)
let freestanding ?path ec (f : file) ~libs ~into ~allow_runtime ~src parts mli_src =
  let part_syms = List.map (fun (t, s) -> (t, Rt_inline.symbols_of_text s)) parts in
  let mli_syms = match mli_src with Some s -> Rt_inline.symbols_of_text s | None -> [] in
  let runtime = List.sort_uniq String.compare (List.concat_map snd part_syms @ mli_syms) in
  let base = Some (Filename.concat into (String.uncapitalize_ascii f.module_name)) in
  let sig_site = Option.value f.sig_site ~default:(file_site ?path f) in
  let needs =
    (if allow_runtime then []
     else
       let outside syms = List.filter (fun s -> not (in_table s)) syms in
       let body_needs = List.concat_map (fun (t, syms) -> List.map (fun s -> symbol_needed (definition_of ec f t s) s) (outside syms)) part_syms in
       let sig_needs = List.map (fun s -> symbol_needed (f.module_name, sig_site) s) (outside mli_syms) in
       body_needs @ sig_needs)
    @ forbidden_in_sig ec f ~allow_runtime sig_site
    @ inlined_type_imports f ~allow_runtime
  in
  match needs with
  | _ :: _ -> Error (Diag.sort needs)
  | [] ->
      let set = Rt_inline.closure_in Rt_inline_eio.all runtime in
      let blocks = (if allow_runtime then [] else [ Rt_inline.module_text set ]) @ [ Rt_inline_eio.module_text set ] in
      let inline = concat "\n\n" (List.filter (( <> ) "") blocks) in
      let body = if inline = "" then src else inline ^ "\n\n" ^ src in
      let nl_rt = List.filter (String.starts_with ~prefix:"Nl_rt.") (Rt_inline.symbols_of_text body) in
      let used = if allow_runtime && nl_rt <> [] then [ runtime_used ?path f nl_rt ] else [] in
      let refs = dotted_refs body @ match mli_src with Some s -> dotted_refs s | None -> [] in
      let links = List.sort_uniq String.compare (libraries_of_symbols refs @ libs) in
      Ok (body, runtime, used, links, base)

(* [file], parsed and checked, through the rest of emission: lowering, the name and library checks, printing,
   the freestanding rule, ocamlformat, the source map *)
let emit_tops ?path ~target ~runtime_checks ~mode (f : file) : (output, Diag.t list) result =
  let f = Erase.file ~runtime_checks f in  (* 06 §5: lemmas emit nothing, whatever was proved *)
  let f = if runtime_checks then Instrument.file f else f in  (* before lowering: it reads the measures *)
  let f = { f with tops = lower_logic f.tops } in
  let collide = collisions f.tops @ captures ~binders:f.binders f.tops in
  let requires, libs = match findlib_requires ~target f with Ok l -> (l, []) | Error ds -> ([], ds) in
  (* module mode: nl_rt.eio is inlined, never linked; a (require ..) library is
     linked; a library-backed prelude module the file mentions without one is refused unless
     [allow_runtime] *)
  let module_libs =
    let tbl = Lazy.force library_table in
    let required = List.filter_map (fun n -> List.assoc_opt n tbl) f.requires in
    let keep = List.filter (fun l -> l <> "nl_rt" && l <> "nl_rt.eio") in
    (* a [unix] needed only by a typed catch row is not refused: module mode
       links it from the arm's [Unix.] reference ([symbol_libs]), as a [Unix.] shim is. Keyed on that
       origin, so a unix-backed prelude module would still be refused *)
    let row_unix = List.mem "unix" (catch_row_libs ~target f) in
    let mentioned = List.filter (fun l -> not (List.mem l required) && not (l = "unix" && row_unix)) (keep requires) in
    match mode with
    | Module { allow_runtime = false; _ } -> (keep required, mentioned)
    | _ -> (keep requires, [])
  in
  let needed = match mode with Module _ -> libraries_needed ?path f (snd module_libs) | Project -> [] in
  if collide @ libs @ needed <> [] then Error (Diag.sort (collide @ libs @ needed))
  else (
    let decl_params = type_params_of f.tops in
    let ec =
      { Emit.user_mods = module_names f.tops; cur_path = []; opens = []; scope_types = []; mut_set = mut_names_of f.tops;
        type_names = List.map fst decl_params; macro_internal = f.macro_internal; decl_params;
        gadt_defs =
          List.filter_map
            (fun (d : typedef) -> match d.ddef with `Gadt cs -> Some (concat "." (d.dpath.modpath @ [ d.dpath.name ]), cs) | _ -> None)
            f.typedefs;
        gadt_heads = f.gadt_heads; import_shims = Emit.import_shims f.imports; import_phantoms = Emit.import_phantoms f.imports;
        inline_types = (match mode with Module _ -> Rt_inline.types @ Rt_inline_eio.types | Project -> []) }
    in
    let printed =
      let scope = ref ec in
      List.fold_left
        (fun acc t ->
          scope := Emit.enter !scope t;
          let ec = !scope in
          match acc with
          | Error _ -> acc
          | Ok parts -> (
              match Emit.top ec t with
              | Some s -> Ok ((t, s) :: parts)
              | None -> acc
              | exception Emit.Unsupported (msg, loc, path) ->
                  let loc, path = if loc = Loc.dummy then Option.value (Emit.site t) ~default:(loc, path) else (loc, path) in
                  Error
                    [ Diag.make ~code:"emit/unsupported" ~span:loc ~path
                        ~fixes:[ hint "rewrite without this construct" ]
                        msg ]))
        (Ok []) f.tops
    in
    match printed with
    | Error ds -> Error ds
    | Ok parts -> (
        let parts = List.rev parts in
        let src = concat "\n\n" (List.map snd parts) ^ "\n" in
        let mli_src =
          match f.file_sig with
          | Some items -> (
              try
                inner_modules_in_sig ec items;
                Ok (Some (Emit.sig_with_internal ec [] items ^ "\n"))
              with Emit.Unsupported (m, l, p) -> Error (m, l, p))
          | None -> Ok None
        in
        match mli_src with
        | Error (m, l, p) ->
            let l, p = if l = Loc.dummy then Option.value f.sig_site ~default:(l, p) else (l, p) in
            Error
              [ Diag.make ~code:"emit/unsupported" ~span:l ~path:p
                  ~fixes:[ hint "rewrite without this construct" ]
                  m ]
        | Ok mli_src -> (
            (* 11 §5 module mode: the freestanding rule, on the emitted text *)
            let staged =
              match mode with
              | Project -> Ok (src, [], [], [], None)
              | Module { into; allow_runtime } -> freestanding ?path ec f ~libs:(fst module_libs) ~into ~allow_runtime ~src parts mli_src
            in
            match staged with
            | Error ds -> Error ds
            | Ok (src, runtime, warnings, links, base) -> (
                let target ext = Option.map (fun b -> b ^ ext) base in
                match format ?target:(target ".ml") ~intf:false src with
                | Error e -> Error [ ocaml_error (sprintf "ocamlformat rejected the emitted .ml: %s" e) ]
                | Ok ml -> (
                    let mli =
                      match mli_src with
                      | None -> Ok None
                      | Some s -> Result.map Option.some (format ?target:(target ".mli") ~intf:true s)
                    in
                    match mli with
                    | Error e -> Error [ ocaml_error (sprintf "ocamlformat rejected the emitted .mli: %s" e) ]
                    | Ok mli ->
                        let from_line = match mode with Module _ -> after_inlined ml | Project -> None in
                        Ok { ml; mli; map = source_map ?from_line f.tops ml; runtime; warnings; links })))))

(* [runtime_checks] (default off; on under --runtime-checks and for nl test): instrument the tree first (06 §8).
   [mode] (default [Project]): see [mode]. [path]: the .nl file, for module mode's file-level diagnostics. *)
let file ?(target = !Target.current) ?(runtime_checks = false) ?(mode = Project) ?path (f : file) : (output, Diag.t list) result =
  (* module mode, and the melange target (nl test runs under ocaml), drop the tests *)
  let f = match (mode, target) with Project, Target.Ocaml -> f | Module _, _ | _, Target.Melange -> { f with tops = drop_tests f.tops } in
  match (mode, main_site ~target f) with
  | Module _, Some site -> Error [ module_main site ]
  | _ -> emit_tops ?path ~target ~runtime_checks ~mode f
