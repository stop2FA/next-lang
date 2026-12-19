(* Deriver dispatch (08 §3): a (type ..) form with (derive ..) clauses to generated nl forms;
   sig items (type t (derive ..)) to the declarations of the derived functions; the stubs
   that `nl expand` prints without --derive (08 §4.2). *)

open Derive_util

type deriver = Show | Eq | Compare | Hash | Yojson | Sexp | Gen | ReqJson | ToReqJson | RouteParams | SqlParams | SqlRow | SqlConflict

let all : (string * deriver) list = List.combine deriver_names [ Show; Eq; Compare; Hash; Yojson; Sexp; Gen; ReqJson; ToReqJson; RouteParams; SqlParams; SqlRow; SqlConflict ]

(* One deriver: its definitions for one type of a group ((fn name, mark, form) each, every
   form's binders carrying its own fresh mark), and its sig items. *)
type impl = {
  generate : fresh_mark:(unit -> int) -> tyinfo list -> tyinfo -> ((string * int * Sexp.t) list, Diag.t list) result;
  sig_vals : name:string -> params:string list -> Sexp.t list;
}

let impls : (deriver * impl) list =
  [ (Show, { generate = Derive_show.generate; sig_vals = Derive_show.sig_vals });
    (Eq, { generate = Derive_eq.generate_eq; sig_vals = Derive_eq.sig_eq });
    (Compare, { generate = Derive_eq.generate_compare; sig_vals = Derive_eq.sig_compare });
    (Hash, { generate = Derive_eq.generate_hash; sig_vals = Derive_eq.sig_hash });
    (Yojson, { generate = Derive_serial.generate_yojson; sig_vals = Derive_serial.sig_yojson });
    (Sexp, { generate = Derive_serial.generate_sexp; sig_vals = Derive_serial.sig_sexp });
    (Gen, { generate = Derive_gen.generate; sig_vals = Derive_gen.sig_vals });
    (ReqJson, { generate = Derive_serial.generate_req_json; sig_vals = Derive_serial.sig_req_json });
    (ToReqJson, { generate = Derive_serial.generate_to_req_json; sig_vals = Derive_serial.sig_to_req_json });
    (RouteParams, { generate = Derive_route.generate; sig_vals = Derive_route.sig_vals });
    (SqlParams, { generate = Derive_sql.generate_params; sig_vals = Derive_sql.sig_params });
    (SqlRow, { generate = Derive_sql.generate_row; sig_vals = Derive_sql.sig_row });
    (SqlConflict, { generate = Derive_sql.generate_conflict; sig_vals = Derive_sql.sig_conflict }) ]

let unsupported name (at : Sexp.t) =
  diag "expand/derive-unsupported" at ~fixes:[ hint "hand-write the function" ]
    (Printf.sprintf "the `%s` deriver is not supported" name)

(* the deriver-name atom [d] in the clauses of a type form (for spans and step paths) *)
let name_atom (tis : tyinfo list) d =
  List.find_map
    (fun ti -> List.find_opt (fun (n : Sexp.t) -> Sexp.ident_name n = Some d) (derivers_of ti.derive_clause))
    tis

type item = {
  deriver : string;
  type_name : string;
  fn : string;  (* the defined name *)
  mark : int;
  clause : Sexp.t;  (* the (derive ..) clause naming the deriver *)
  name_at : Sexp.t;  (* the deriver's name in it *)
  form : Sexp.t;
}

let has_derive (sx : Sexp.t) =
  match members sx with exception Shape -> false | ms -> List.exists (fun (_, _, c) -> c <> None) ms

(* The generated forms, in order: for each deriver listed, for each type of the group, that
   deriver's definitions. On any error diagnostic nothing is generated. *)
let expand_type_items ~fresh_mark (sx : Sexp.t) : item list * Diag.t list =
  match parse_type_form sx with
  | Error ds -> ([], ds)
  | Ok (tis, derivers) -> (
      let per =
        List.map
          (fun d ->
            let at = Option.value (name_atom tis d) ~default:sx in
            let clause =
              Option.value ~default:sx
                (List.find_map
                   (fun ti -> if List.exists (fun (n : Sexp.t) -> n == at) (derivers_of ti.derive_clause) then Some ti.derive_clause else None)
                   tis)
            in
            match List.assoc_opt (List.assoc d all) impls with
            | None -> Error [ unsupported d at ]
            | Some impl ->
                let rs = List.map (fun ti -> (ti, impl.generate ~fresh_mark tis ti)) tis in
                let errs = List.concat_map (fun (_, r) -> match r with Error ds -> ds | Ok _ -> []) rs in
                if errs <> [] then Error errs
                else
                  Ok
                    (List.concat_map
                       (fun (ti, r) ->
                         match r with
                         | Ok defs ->
                             List.map
                               (fun (fn, mark, form) ->
                                 { deriver = d; type_name = ti.name; fn; mark; clause; name_at = at; form = stamp at.span form })
                               defs
                         | Error _ -> [])
                       rs))
          derivers
      in
      match List.concat_map (function Error ds -> ds | Ok _ -> []) per with
      | [] -> (List.concat_map (function Ok l -> l | Error _ -> []) per, [])
      | ds ->
          (* one expand/derive-key-dup per variant, not one per codec deriver *)
          let seen = ref [] in
          let ds =
            List.filter
              (fun (d : Diag.t) ->
                d.code <> "expand/derive-key-dup"
                || (not (List.mem d.message !seen)) && (seen := d.message :: !seen; true))
              ds
          in
          ([], ds))

let expand_type ~fresh_mark sx =
  let items, ds = expand_type_items ~fresh_mark sx in
  (List.map (fun i -> i.form) items, ds)

(* A sig item (type tyhead (derive d+)) or (type tyhead tydef (derive d+)): the item without the
   clause, then the declarations of the derived functions (08 §3.4). Any other item unchanged. *)
let sig_items (it : Sexp.t) : Sexp.t list * Diag.t list =
  let restamp (t : Sexp.t) = Sexp.repath it.path (stamp it.span t) in
  match it.node with
  | List (Paren, (t :: h :: rest as kids)) when Sexp.ident_name t = Some "type" && rest <> [] && is_derive (List.nth kids (List.length kids - 1)) -> (
      let clause = List.nth kids (List.length kids - 1) in
      let kept = List.filteri (fun i _ -> i < List.length kids - 1) kids in
      match (tyhead h, List.find_map inline_ctor_of rest) with
      | exception Shape -> ([ it ], [])
      | _, Some c -> ([ { it with node = List (Paren, kept) } ], [ inline_refusal c ])
      | (name, _), None when List.exists is_once_atom rest ->
          (* no deriver on a once type, a sig's included *)
          ( [ { it with node = List (Paren, kept) } ],
            [ diag "expand/derive-once" clause
                ~fixes:[ hint "write the observers by hand, taking the value as (borrow x)" ]
                (Printf.sprintf "cannot derive for the once type `%s`: a derived function uses the value freely"
                   (if String.length name > 40 then String.sub name 0 37 ^ "..." else name)) ] )
      | (name, params), None ->
          let names = derivers_of clause in
          let ds, vals =
            List.fold_left
              (fun (ds, vals) (n : Sexp.t) ->
                match Option.bind (Sexp.ident_name n) (fun s -> List.assoc_opt s all) with
                | None ->
                    let s = Sexp.to_string n in
                    let fixes =
                      match nearest s deriver_names with
                      | Some c ->
                          [ { Diag.title = "use " ^ c; applicability = Maybe; kind = None; cls = Local;
                              edits = [ Replace { file = n.span.file; path = n.path; replace = c } ] } ]
                      | None -> [ hint ("derivers are " ^ String.concat ", " deriver_names) ]
                    in
                    (ds @ [ diag "expand/derive-unknown" n ~fixes (Printf.sprintf "unknown deriver `%s`" s) ], vals)
                | Some d -> (
                    match List.assoc_opt d impls with
                    | None -> (ds @ [ unsupported (Option.get (Sexp.ident_name n)) n ], vals)
                    | Some impl -> (ds, vals @ impl.sig_vals ~name ~params)))
              ([], []) names
          in
          if ds <> [] then ([ { it with node = List (Paren, kept) } ], ds)
          else ({ it with node = List (Paren, kept) } :: List.map restamp vals, []))
  | _ -> ([ it ], [])

let stub ~type_name ~deriver = list [ atom "derived"; atom type_name; atom deriver ]
