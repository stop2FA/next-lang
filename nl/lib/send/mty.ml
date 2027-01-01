(* Moded types. See mty.mli for the arity, variance and order rules. *)

type mode = Sendable | Local
type t = Arrow of mode * t list * t | Var of int * bool | Con of Ty.path * t list | Tuple of t list
type failure = { at : int list; kind : [ `Mode | `Demand | `Var | `Inv | `Arity ] }

let row_path : Ty.path = { modpath = []; name = "$row" }

let rec plain (t : Ty.t) : t =
  match Ty.repr t with
  | TVar { contents = Unbound (id, _) } -> Var (id, false)
  | TVar { contents = Link t } -> plain t
  | TCon (p, args) -> Con (p, List.map plain args)
  | TArrow (_, a, r) -> Arrow (Local, [ plain a ], plain r)
  | TTuple ts -> Tuple (List.map plain ts)
  | TRow r -> Con (row_path, List.filter_map (fun (_, p) -> Option.map plain p) (Ty.view_row r).tags)

(* ---------- of_written ---------- *)

let rec flag_ids acc = function
  | Arrow (_, ps, r) -> flag_ids (List.fold_left flag_ids acc ps) r
  | Var (id, true) -> id :: acc
  | Var (_, false) -> acc
  | Con (_, ts) | Tuple ts -> List.fold_left flag_ids acc ts

(* A locally abstract constant's id ([Ty.abstract]: its path is ["$abs"; id] or ["$abs"; id; "arm"]). *)
let abstract_id (p : Ty.path) = match p.modpath with "$abs" :: id :: _ -> int_of_string_opt id | _ -> None

(* The local sentinel for a GADT constructor variable an index mentions other than through
   grade-reflecting constructors (Grade's G-Data for GADTs): prints as [$index.a]. *)
let index_var name : t = Con ({ modpath = [ "$index" ]; name }, [])
let is_index_var (p : Ty.path) = p.modpath = [ "$index" ]

let rec set_flags ids = function
  | Arrow (m, ps, r) -> Arrow (m, List.map (set_flags ids) ps, set_flags ids r)
  | Var (id, f) -> Var (id, f || List.mem id ids)
  | Con (p, []) as c when Ty.is_abstract p -> (
      (* the same annotation variable written (sendable a) elsewhere in the type *)
      match abstract_id p with Some id when List.mem id ids -> Var (id, true) | _ -> c)
  | Con (p, ts) -> Con (p, List.map (set_flags ids) ts)
  | Tuple ts -> Tuple (List.map (set_flags ids) ts)

(* Peel [n] arrows off a Ty: the parameters and the remainder, or None when there are fewer. *)
let rec peel n (t : Ty.t) =
  if n = 0 then Some ([], t)
  else
    match Ty.repr t with
    | TArrow (_, a, r) -> Option.map (fun (ps, rest) -> (a :: ps, rest)) (peel (n - 1) r)
    | _ -> None

type expand = string list -> string -> Ast.ty list -> Ast.ty option

(* [ex]: a written alias's body; [fuel] bounds alias chains (a cycle is a type
   error, reported by Infer, and never reaches here). *)
let rec zip ~(ex : expand) ~fuel (w : Ast.ty) (t : Ty.t) : t =
  let zip = zip ~ex ~fuel in
  let t = Ty.repr t in
  match (w, t) with
  | TRefine (_, w, _), _ -> zip w t
  | TSendable w, _ -> (
      (* after the inner match, so (sendable cb) with cb an arrow alias is a Sendable arrow too *)
      match zip w t with
      | Arrow (_, ps, r) -> Arrow (Sendable, ps, r)
      | Var (id, _) -> Var (id, true)
      | Con (p, []) as m when Ty.is_abstract p -> (
          (* (sendable a) over a locally abstract constant: the annotation variable, sendable *)
          match abstract_id p with Some id -> Var (id, true) | None -> m)
      | m -> m)
  | TVar _, TVar { contents = Unbound (id, _) } -> Var (id, false)
  | TVar _, TCon (p, []) when Ty.is_abstract p ->
      (* a locally abstract constant prints by its bare name: never a user alias of that name *)
      Con (p, [])
  | TArrow (args, r), _ -> (
      match peel (List.length args) t with
      | Some (ps, rest) when args <> [] -> Arrow (Local, List.map2 (fun (_, w) p -> zip w p) args ps, zip r rest)
      | _ -> plain t)
  | TName (_, n, args), TCon (p, targs) when p.name = n && List.length args = List.length targs && not (Ty.is_abstract p) ->
      Con (p, List.map2 zip args targs)
  | TName (q, n, args), _ when fuel > 0 -> (
      (* an alias: its written body, so (sendable cb) with (type cb (-> int int int)) keeps the
         written arity and every (sendable ..) the body writes *)
      match ex q n args with Some body -> zip_alias ~ex ~fuel:(fuel - 1) body t | None -> plain t)
  | TVar n, _ when fuel > 0 -> (
      (* a lowercase name the reader could not tell from a variable (Core_parse): an alias here *)
      match ex [] n [] with Some body -> zip_alias ~ex ~fuel:(fuel - 1) body t | None -> plain t)
  | TTuple ws, TTuple ts when List.length ws = List.length ts -> Tuple (List.map2 zip ws ts)
  | TResult (w, RowType e), TCon (p, [ x; y ]) when p.name = "result" -> Con (p, [ zip w x; zip e y ])
  | TResult (w, Row wtags), TCon (p, [ x; TRow r ]) when p.name = "result" ->
      let payload tag pt =
        match List.assoc_opt tag wtags with
        | Some [ w ] -> zip w pt
        | Some (_ :: _ :: _ as ws) -> zip (TTuple ws) pt
        | _ -> plain pt
      in
      let row = List.filter_map (fun (tag, p) -> Option.map (payload tag) p) (Ty.view_row r).tags in
      Con (p, [ zip w x; Con (row_path, row) ])
  | _ -> plain t

and zip_alias ~ex ~fuel body t = zip ~ex ~fuel body t

(* A GADT-matching fn's locally abstract constants back to the annotation variables they stand for
   (ids from [abstract_id]), so its Mty instantiates at a call as a scheme's variables do and its
   body grades them G-Var (rigid); a written (sendable a) is already [Var (id, true)]. Arm-local
   constants stay constants (local: no annotation can declare them sendable). *)
let rec unabstract = function
  | Con (p, []) as c when Ty.is_abstract p && not (Ty.is_arm_local p) -> (
      match abstract_id p with Some id -> Var (id, false) | None -> c)
  | Con (p, ts) -> Con (p, List.map unabstract ts)
  | Tuple ts -> Tuple (List.map unabstract ts)
  | Arrow (m, ps, r) -> Arrow (m, List.map unabstract ps, unabstract r)
  | Var _ as v -> v

let no_expand : expand = fun _ _ _ -> None

let of_written ?(expand = no_expand) w t =
  let m = zip ~ex:expand ~fuel:32 w t in
  match flag_ids [] m with [] -> m | ids -> set_flags ids m

(* ---------- written aliases ---------- *)

let rec subst_written s (w : Ast.ty) : Ast.ty =
  let go = subst_written s in
  match w with
  | TVar v -> ( match List.assoc_opt v s with Some x -> x | None -> w)
  | TName (q, n, args) -> TName (q, n, List.map go args)
  | TTuple ws -> TTuple (List.map go ws)
  | TArrow (args, r) -> TArrow (List.map (fun (x, a) -> (x, go a)) args, go r)
  | TRefine (x, w, p) -> TRefine (x, go w, p)
  | TResult (w, RowType e) -> TResult (go w, RowType (go e))
  | TResult (w, Row tags) -> TResult (go w, Row (List.map (fun (c, ts) -> (c, List.map go ts)) tags))
  | TSendable w -> TSendable (go w)

let expander (f : Tast.file) : string list -> expand =
  let aliases = ref [] in
  let rec walk mp tops =
    List.iter
      (function
        | Tast.TType ds ->
            List.iter
              (fun (d : Ast.tydecl) -> match d.tdef with Alias w -> aliases := (mp, d.tname.name, d.tparams, w) :: !aliases | _ -> ())
              ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> walk (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  walk [] f.tops;
  let aliases = List.rev !aliases in
  fun inside q n args ->
    (* innermost-outward from the module path the type is written in: [inside @ q], then each
       enclosing module's, then the top level's *)
    let rec scopes mp = (mp @ q) :: (match List.rev mp with _ :: r -> scopes (List.rev r) | [] -> []) in
    List.find_map
      (fun path ->
        List.find_map
          (fun (mp, n', ps, w) -> if n' = n && mp = path && List.length ps = List.length args then Some (subst_written (List.combine ps args) w) else None)
          aliases)
      (scopes inside)

(* ---------- sub ---------- *)

let ill_formed () = invalid_arg "Mty: an arrow with no parameters"
let rec drop n l = if n = 0 then l else match l with [] -> [] | _ :: l -> drop (n - 1) l
let rec take n l = if n = 0 then [] else match l with [] -> [] | x :: l -> x :: take (n - 1) l
let ( >>| ) a f = match a with Some _ -> a | None -> f ()
let at i = Option.map (fun f -> { f with at = i :: f.at })

(* [le a b]: lower [a] ⊑ upper [b]. [vlow]: [a] is the original value side (for the Var rule);
   [neg]: odd number of arrow parameters above (the label); [flags]: apply the Var rule. *)
let rec le ~variance ~flags ~vlow ~neg a b =
  let le' = le ~variance ~flags in
  match (a, b) with
  | Arrow (_, [], _), _ | _, Arrow (_, [], _) -> ill_formed ()
  | Arrow (ma, pa, ra), Arrow (mb, pb, rb) ->
      let na = List.length pa and nb = List.length pb in
      let k = min na nb in
      let rec params i pa pb =
        match (pa, pb) with
        | x :: pa, y :: pb when i < k -> at i (le' ~vlow:(not vlow) ~neg:(not neg) y x) >>| fun () -> params (i + 1) pa pb
        | _ -> None
      in
      (if ma = Local && mb = Sendable then Some { at = []; kind = (if neg then `Demand else `Mode) } else None)
      >>| (fun () -> params 0 pa pb)
      >>| fun () ->
      if na = nb then at k (le' ~vlow ~neg ra rb)
      else if na > nb then
        (* lower n-ary against upper curried: the lower's remainder is Local (its mode after the first
           arguments is m ⊔ g(args), which Mty cannot compute, 07 §5.1) *)
        at k (le' ~vlow ~neg (Arrow (Local, drop k pa, ra)) rb)
      else (* lower curried against upper n-ary: the lower's inner arrow must meet the upper's mode *)
        at k (le' ~vlow ~neg ra (Arrow (mb, drop k pb, rb)))
  | Var (_, fa), Var (_, fb) ->
      let fv, ft = if vlow then (fa, fb) else (fb, fa) in
      if flags && fv && not ft then Some { at = []; kind = `Var } else None
  | Con (p, xs), Con (q, ys) when p = q && List.length xs = List.length ys ->
      let vs = if p = row_path then List.map (fun _ -> Variance.Co) xs else variance p in
      let var i = match List.nth_opt vs i with Some x -> x | None -> Variance.Inv in
      let rec args i xs ys =
        match (xs, ys) with
        | x :: xs, y :: ys ->
            (match var i with
            | Variance.Co -> at i (le' ~vlow ~neg x y)
            | Inv -> at i (le' ~vlow ~neg x y) >>| fun () -> at i (le' ~vlow:(not vlow) ~neg y x))
            >>| fun () -> args (i + 1) xs ys
        | _ -> None
      in
      args 0 xs ys
  | Tuple xs, Tuple ys when List.length xs = List.length ys ->
      let rec args i xs ys =
        match (xs, ys) with x :: xs, y :: ys -> at i (le' ~vlow ~neg x y) >>| (fun () -> args (i + 1) xs ys) | _ -> None
      in
      args 0 xs ys
  | _ -> None

let sub ~variance v t = le ~variance ~flags:true ~vlow:true ~neg:false v t

(* ---------- join / meet ---------- *)

let jmode a b = if a = Local || b = Local then Local else Sendable
let mmode a b = if a = Sendable || b = Sendable then Sendable else Local

exception Join of failure

(* [up]: join when true, meet when false; parameters flip. The (sendable a) flag is a property of
   the scheme, so it is or'ed at every position. *)
let join ~variance a b =
  let fail at kind = raise (Join { at; kind }) in
  let under i f = try f () with Join e -> raise (Join { e with at = i :: e.at }) in
  let rec lub up a b =
    match (a, b) with
    | Arrow (_, [], _), _ | _, Arrow (_, [], _) -> ill_formed ()
    | Arrow (ma, pa, ra), Arrow (mb, pb, rb) ->
        let n = List.length pa in
        if n <> List.length pb then fail [] `Arity;
        let ps = List.mapi (fun i (x, y) -> under i (fun () -> lub (not up) x y)) (List.combine pa pb) in
        Arrow ((if up then jmode else mmode) ma mb, ps, under n (fun () -> lub up ra rb))
    | Var (i, fa), Var (_, fb) -> Var (i, fa || fb)
    | Con (p, xs), Con (q, ys) when p = q && List.length xs = List.length ys ->
        let vs = if p = row_path then List.map (fun _ -> Variance.Co) xs else variance p in
        let var i = match List.nth_opt vs i with Some x -> x | None -> Variance.Inv in
        Con
          ( p,
            List.mapi
              (fun i (x, y) ->
                under i (fun () ->
                    (match var i with
                    | Variance.Co -> ()
                    | Inv ->
                        let same =
                          le ~variance ~flags:false ~vlow:true ~neg:false x y = None
                          && le ~variance ~flags:false ~vlow:true ~neg:false y x = None
                        in
                        if not same then fail [] `Inv);
                    lub up x y))
              (List.combine xs ys) )
    | Tuple xs, Tuple ys when List.length xs = List.length ys ->
        Tuple (List.mapi (fun i (x, y) -> under i (fun () -> lub up x y)) (List.combine xs ys))
    | _ -> a
  in
  match lub true a b with t -> Ok t | exception Join e -> Error e

(* ---------- bind / subst ---------- *)

let bind s i =
  let rec go acc s i =
    match (s, i) with
    | Var (id, _), _ -> if List.mem_assoc id acc then acc else (id, i) :: acc
    | Arrow (_, [], _), _ | _, Arrow (_, [], _) -> ill_formed ()
    | Arrow (ms, ps, rs), Arrow (_, pi, ri) ->
        let k = min (List.length ps) (List.length pi) in
        let acc = List.fold_left2 go acc (take k ps) (take k pi) in
        let rs = match drop k ps with [] -> rs | ps -> Arrow (ms, ps, rs) in
        (* the instance applied to fewer arguments than it takes: the remainder holds those arguments, so it is
           Local, as in [le] (keeping its own mode let `(apply bump r)` carry a ref into a sendable function) *)
        let ri = match drop k pi with [] -> ri | pi -> Arrow (Local, pi, ri) in
        go acc rs ri
    | Con (p, xs), Con (q, ys) when p = q && List.length xs = List.length ys -> List.fold_left2 go acc xs ys
    | Tuple xs, Tuple ys when List.length xs = List.length ys -> List.fold_left2 go acc xs ys
    | _ -> acc
  in
  List.rev (go [] s i)

let rec subst m = function
  | Var (id, _) as v -> ( match List.assoc_opt id m with Some x -> x | None -> v)
  | Arrow (md, ps, r) -> Arrow (md, List.map (subst m) ps, subst m r)
  | Con (p, ts) -> Con (p, List.map (subst m) ts)
  | Tuple ts -> Tuple (List.map (subst m) ts)

(* ---------- printing ---------- *)

let to_string t =
  let names = ref [] in
  let name id =
    match List.assoc_opt id !names with
    | Some s -> s
    | None ->
        let s = Ty.var_name (List.length !names) in
        names := (id, s) :: !names;
        s
  in
  let b = Buffer.create 64 in
  let add = Buffer.add_string b in
  let rec go = function
    | Var (id, false) -> add (name id)
    | Var (id, true) -> add "(sendable "; add (name id); add ")"
    | Con (p, []) -> add (if p = row_path then "(|)" else Ty.path_to_string p)
    | Con (p, args) ->
        add (if p = row_path then "(|" else "(" ^ Ty.path_to_string p);
        List.iter (fun a -> add " "; go a) args;
        add ")"
    | Tuple ts -> add "(tuple"; List.iter (fun a -> add " "; go a) ts; add ")"
    | Arrow (m, ps, r) ->
        if m = Sendable then add "(sendable ";
        add "(->";
        List.iter (fun a -> add " "; go a) (ps @ [ r ]);
        add ")";
        if m = Sendable then add ")"
  in
  go t;
  Buffer.contents b

(* [subst] that keeps a (sendable a) flag when the variable is replaced by a variable *)
let rec subst_keep b = function
  | Var (id, fl) as v -> ( match List.assoc_opt id b with Some (Var (j, fj)) -> Var (j, fj || fl) | Some x -> x | None -> v)
  | Arrow (m, ps, r) -> Arrow (m, List.map (subst_keep b) ps, subst_keep b r)
  | Con (p, ts) -> Con (p, List.map (subst_keep b) ts)
  | Tuple ts -> Tuple (List.map (subst_keep b) ts)

let rec requalify ~names ~into = function
  | Con ({ modpath = []; name }, ts) when List.mem name names -> Con ({ modpath = into; name }, List.map (requalify ~names ~into) ts)
  | Con (p, ts) -> Con (p, List.map (requalify ~names ~into) ts)
  | Tuple ts -> Tuple (List.map (requalify ~names ~into) ts)
  | Arrow (m, ps, r) -> Arrow (m, List.map (requalify ~names ~into) ps, requalify ~names ~into r)
  | Var _ as v -> v
