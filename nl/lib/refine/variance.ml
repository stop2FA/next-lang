(* Variance of type parameters: a greatest fixpoint over every known definition. *)

type variance = Co | Inv
type t = { memo : (string, variance list) Hashtbl.t Lazy.t }

let covariant = [ "list"; "option"; "result"; "iarray" ]

(* One pass: the variances of [d] given the current table [cur] for every other type. *)
let step cur (d : Tast.typedef) =
  let rec occurs id t =
    match Ty.repr t with
    | TVar { contents = Unbound (i, _) } -> i = id
    | TVar { contents = Link t } -> occurs id t
    | TCon (_, ts) | TTuple ts -> List.exists (occurs id) ts
    | TArrow (_, a, r) -> occurs id a || occurs id r
    | TRow r -> List.exists (function _, Some p -> occurs id p | _, None -> false) (Ty.view_row r).tags
  in
  (* every occurrence of [id] in [t] is at a covariant position *)
  let rec pos id t =
    match Ty.repr t with
    | TVar _ -> true
    | TCon (p, ts) ->
        let vs = Option.value (Hashtbl.find_opt cur (Ty.path_to_string p)) ~default:[] in
        List.for_all2 (fun v a -> if v = Co then pos id a else not (occurs id a))
          (List.filteri (fun i _ -> i < List.length ts) (vs @ List.map (fun _ -> Inv) ts)) ts
    | TTuple ts -> List.for_all (pos id) ts
    | TArrow (_, a, r) -> (not (occurs id a)) && pos id r
    | TRow r -> List.for_all (function _, Some p -> pos id p | _, None -> true) (Ty.view_row r).tags
  in
  let ok id =
    match d.ddef with
    | `Variant cs -> List.for_all (fun (_, args) -> List.for_all (pos id) args) cs
    | `Record fs -> List.for_all (fun (_, t, m) -> if m then not (occurs id t) else pos id t) fs
    | `Alias t -> pos id t
    | `Gadt _ | `Abstract -> false  (* a GADT is invariant in every parameter *)
  in
  List.map (fun id -> if ok id then Co else Inv) d.dparams

let solve defs =
  let cur = Hashtbl.create 32 in
  let all = Tydefs.all defs in
  let fixed (d : Tast.typedef) =
    let p = Ty.path_to_string d.dpath in
    if d.dpath.modpath = [] && List.mem d.dpath.name covariant && Tydefs.from_prelude defs d then Some (List.map (fun _ -> Co) d.dparams)
    else if Tydefs.sealed defs p then Some (List.map (fun _ -> Inv) d.dparams)
    else match d.ddef with `Gadt _ | `Abstract -> Some (List.map (fun _ -> Inv) d.dparams) | _ -> None
  in
  List.iter
    (fun (d : Tast.typedef) ->
      let p = Ty.path_to_string d.dpath in
      if not (Hashtbl.mem cur p) then
        Hashtbl.replace cur p (match fixed d with Some vs -> vs | None -> List.map (fun _ -> Co) d.dparams))
    all;
  (* a prelude definition a file type of the same path shadows takes no part *)
  let current (d : Tast.typedef) = match Tydefs.find defs (Ty.path_to_string d.dpath) with Some d' -> d' == d | None -> false in
  let open_ = List.filter (fun d -> fixed d = None && current d) all in
  let rec loop () =
    let changed =
      List.fold_left
        (fun ch (d : Tast.typedef) ->
          let p = Ty.path_to_string d.dpath in
          let old = Hashtbl.find cur p in
          (* demotion only: a parameter once invariant stays invariant *)
          let nw = List.map2 (fun o n -> if o = Inv then Inv else n) old (step cur d) in
          if nw <> old then (Hashtbl.replace cur p nw; true) else ch)
        false open_
    in
    if changed then loop ()
  in
  loop ();
  cur

let table defs = { memo = lazy (solve defs) }
let of_type t p = Option.value (Hashtbl.find_opt (Lazy.force t.memo) (Ty.path_to_string p)) ~default:[]
