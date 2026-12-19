(* Type definitions by path: the file's (Tast.file.typedefs) over the prelude's. *)

type t = { tbl : (string, Tast.typedef) Hashtbl.t; sealed : string list; all : Tast.typedef list; prelude : Tast.typedef list }

let list_def =
  let id = Ty.fresh_id () in
  let a = Ty.TVar (ref (Ty.Unbound (id, 1))) in
  { Tast.dpath = { modpath = []; name = "list" }; dparams = [ id ];
    ddef = `Variant [ ("[]", []); ("::", [ a; Ty.list_ a ]) ] }

(* A GADT constructor's own variables as (written name, id) (Env.ctor_info.cgadt, cparams). *)
let gadt_vars (ci : Env.ctor_info) =
  match ci.cgadt with
  | Some ns when List.compare_lengths ns ci.cparams = 0 -> List.combine ns ci.cparams
  | _ -> List.map (fun id -> ("", id)) ci.cparams

(* Every type the prelude environment declares, ctors and fields read back from its tables. *)
let prelude_defs =
  lazy
    (let rec walk (m : Env.modenv) =
       let own =
         Hashtbl.fold
           (fun _ (d : Env.tydecl) acc ->
             let ddef =
               match d.tdef with
               | `Variant tags ->
                   `Variant
                     (List.map
                        (fun c -> match Hashtbl.find_opt m.ctors c with Some (ci : Env.ctor_info) -> (c, ci.cargs) | None -> (c, []))
                        tags)
               | `Record names ->
                   `Record
                     (List.filter_map
                        (fun f ->
                          Option.map (fun (fi : Env.field_info) -> (f, fi.fty, fi.fmutable)) (Hashtbl.find_opt m.fields f))
                        names)
               | `Gadt tags ->
                   `Gadt
                     (List.filter_map
                        (fun c ->
                          Option.map (fun (ci : Env.ctor_info) -> (c, gadt_vars ci, ci.cargs, ci.cresult)) (Hashtbl.find_opt m.ctors c))
                        tags)
               | `Alias t -> `Alias t
               | `Abstract -> `Abstract
             in
             { Tast.dpath = d.tpath; dparams = d.tparams; ddef } :: acc)
           m.types []
       in
       let subs = Hashtbl.fold (fun _ sub acc -> walk sub @ acc) m.modules [] in
       own @ subs
     in
     let defs = List.filter (fun (d : Tast.typedef) -> d.dpath.name <> "list" || d.dpath.modpath <> []) (walk (Env.prelude ())) in
     let key (d : Tast.typedef) = Ty.path_to_string d.dpath in
     list_def :: List.sort (fun a b -> compare (key a) (key b)) defs)

(* Types a signature declares abstract: (type (t a)) with no definition. *)
let rec sealed_in mp (tops : Tast.top list) =
  let abstract mp items =
    List.filter_map
      (function Tast.SigType (n, _, None, _, _) -> Some (String.concat "." (mp @ [ n ])) | _ -> None)
      items
  in
  List.concat_map
    (function
      | Tast.TModule { name; sg; body; _ } | TFunctor { name; sg; body; _ } ->
          let mp' = mp @ [ name ] in
          Option.fold ~none:[] ~some:(abstract mp') sg @ sealed_in mp' body
      | _ -> [])
    tops

let make (f : Tast.file) =
  let tbl = Hashtbl.create 32 in
  let prelude = Lazy.force prelude_defs in
  List.iter (fun (d : Tast.typedef) -> Hashtbl.replace tbl (Ty.path_to_string d.dpath) d) prelude;
  List.iter (fun (d : Tast.typedef) -> Hashtbl.replace tbl (Ty.path_to_string d.dpath) d) f.typedefs;
  let file_sealed =
    match f.file_sig with
    | Some items -> List.filter_map (function Tast.SigType (n, _, None, _, _) -> Some n | _ -> None) items
    | None -> []
  in
  { tbl; sealed = file_sealed @ sealed_in [] f.tops; all = f.typedefs @ prelude; prelude }

let find t p = Hashtbl.find_opt t.tbl p
let sealed t p = List.mem p t.sealed
let all t = t.all
let from_prelude t d = List.memq d t.prelude
