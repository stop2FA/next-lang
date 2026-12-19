(* the renderer. [Make (D)] reconciles each new [Ui.node] tree against the
   previous one over a DOM [D]: the same tag keeps its node and updates attributes, properties and
   children; a different tag or kind replaces it; listeners are removed and re-added every render, so a
   handler closes over the latest world. [N_keyed] children match the previous children by key first
   (first unused match), the rest by position; matched nodes move by remove + append. Stdlib only, every
   Stdlib module qualified: module mode inlines this file inside its own [module Nl_rt]. A native form
   submit would put every named field in the URL, so a [form] always has a [submit] listener ([bind]):
   a form without [on_submit] gets [D.add_prevent_default], a listener that only prevents the default and
   that a DOM may tell apart from a handler (the fake DOM's [fire] reports it as no handler). Properties are set
   after children, in [create] and in [patch]: a [select]'s value needs its options
   present, and an option's selectedness is settled by the select it is in. *)

module type DOM = sig
  type node
  type event

  val create_element : string -> node
  val create_text : string -> node
  val set_text : node -> string -> unit
  val set_attribute : node -> string -> string -> unit
  val remove_attribute : node -> string -> unit
  val set_property : node -> Ui.prop -> unit
  val remove_property : node -> string -> unit
  val set_inner_html : node -> string -> unit
  val append : node -> node -> unit
  val replace : node -> old:node -> node -> unit
  val remove : node -> node -> unit
  val add_listener : node -> string -> (event -> unit) -> unit
  val add_prevent_default : node -> string -> unit
  val remove_listener : node -> string -> unit
  val child_count : node -> int
  val nth_child : node -> int -> node
  val event_value : event -> string
  val event_fields : event -> Ui.form
  val prevent_default : event -> unit
end

module Make (D : DOM) : sig type 'a t val mount : D.node -> ('a -> unit) -> 'a t val render : 'a t -> 'a Ui.node -> unit end = struct
  type 'a r = { vn : 'a Ui.node; key : string option; dom : D.node; kids : 'a r list; evs : string list }

  type 'a t = { root : D.node; dispatch : 'a -> unit; mutable top : 'a r list }

  let mount (root : D.node) (dispatch : 'a -> unit) : 'a t = { root; dispatch; top = [] }

  let rec unkey (key : string option) (n : 'a Ui.node) : string option * 'a Ui.node =
    match n with
    | Ui.N_keyed (k, inner) -> unkey (match key with None -> Some k | Some _ -> key) inner
    | Ui.N_el _ | Ui.N_text _ | Ui.N_html _ -> (key, n)

  let prop_name (p : Ui.prop) : string =
    match p with Ui.P_value _ -> "value" | Ui.P_checked _ -> "checked" | Ui.P_disabled _ -> "disabled" | Ui.P_selected _ -> "selected"

  let event_name (h : 'a Ui.handler) : string =
    match h with
    | Ui.H_click _ -> "click"
    | Ui.H_input _ -> "input"
    | Ui.H_change _ -> "change"
    | Ui.H_submit _ -> "submit"
    | Ui.H_key_down _ -> "keydown"

  let fire (dispatch : 'a -> unit) (h : 'a Ui.handler) (e : D.event) : unit =
    match h with
    | Ui.H_click a -> dispatch a
    | Ui.H_input f | Ui.H_change f | Ui.H_key_down f -> dispatch (f (D.event_value e))
    | Ui.H_submit f ->
        D.prevent_default e;
        dispatch (f (D.event_fields e))

  let attrs_of (attrs : 'a Ui.attr list) : (string * string) list =
    Stdlib.List.fold_left
      (fun acc a ->
        match a with
        | Ui.A_attr (k, v) -> if Stdlib.List.mem_assoc k acc then Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) acc else acc @ [ (k, v) ]
        | Ui.A_prop _ | Ui.A_on _ -> acc)
      [] attrs

  let props_of (attrs : 'a Ui.attr list) : Ui.prop list =
    Stdlib.List.filter_map (fun a -> match a with Ui.A_prop p -> Some p | Ui.A_attr _ | Ui.A_on _ -> None) attrs

  let bind (dispatch : 'a -> unit) (dom : D.node) (tag : string) (attrs : 'a Ui.attr list) : string list =
    let hs = Stdlib.List.filter_map (fun a -> match a with Ui.A_on h -> Some h | Ui.A_attr _ | Ui.A_prop _ -> None) attrs in
    let names = Stdlib.List.fold_left (fun acc h -> let n = event_name h in if Stdlib.List.mem n acc then acc else acc @ [ n ]) [] hs in
    let names = if tag = "form" && not (Stdlib.List.mem "submit" names) then names @ [ "submit" ] else names in
    Stdlib.List.iter
      (fun n ->
        match Stdlib.List.filter (fun h -> event_name h = n) hs with
        | [] -> D.add_prevent_default dom n
        | mine -> D.add_listener dom n (fun e -> Stdlib.List.iter (fun h -> fire dispatch h e) mine))
      names;
    names

  let rec create (dispatch : 'a -> unit) (n : 'a Ui.node) : 'a r =
    let key, vn = unkey None n in
    match vn with
    | Ui.N_text s -> { vn; key; dom = D.create_text s; kids = []; evs = [] }
    | Ui.N_html s ->
        let dom = D.create_element "span" in
        D.set_inner_html dom s;
        { vn; key; dom; kids = []; evs = [] }
    | Ui.N_el (tag, attrs, children) ->
        let dom = D.create_element tag in
        Stdlib.List.iter (fun (k, v) -> D.set_attribute dom k v) (attrs_of attrs);
        let evs = bind dispatch dom tag attrs in
        let kids = Stdlib.List.rev (Stdlib.List.rev_map (create dispatch) children) in
        Stdlib.List.iter (fun k -> D.append dom k.dom) kids;
        Stdlib.List.iter (fun p -> D.set_property dom p) (props_of attrs);
        { vn; key; dom; kids; evs }
    | Ui.N_keyed (_, inner) -> { (create dispatch inner) with key }

  let rec patch (dispatch : 'a -> unit) (parent : D.node) (old : 'a r) (n : 'a Ui.node) : 'a r =
    let key, vn = unkey None n in
    let fresh () =
      let r = create dispatch n in
      D.replace parent ~old:old.dom r.dom;
      r
    in
    match (old.vn, vn) with
    | Ui.N_text a, Ui.N_text b ->
        if a <> b then D.set_text old.dom b;
        { old with vn; key }
    | Ui.N_html a, Ui.N_html b ->
        if a <> b then D.set_inner_html old.dom b;
        { old with vn; key }
    | Ui.N_el (t0, a0, _), Ui.N_el (t1, a1, children) when t0 = t1 ->
        let dom = old.dom in
        let olda = attrs_of a0 and newa = attrs_of a1 in
        Stdlib.List.iter (fun (k, _) -> if not (Stdlib.List.mem_assoc k newa) then D.remove_attribute dom k) olda;
        Stdlib.List.iter (fun (k, v) -> if Stdlib.List.assoc_opt k olda <> Some v then D.set_attribute dom k v) newa;
        Stdlib.List.iter (fun e -> D.remove_listener dom e) old.evs;
        let evs = bind dispatch dom t1 a1 in
        let kids = reconcile dispatch dom old.kids children in
        let newp = props_of a1 in
        Stdlib.List.iter
          (fun p -> let nm = prop_name p in if not (Stdlib.List.exists (fun q -> prop_name q = nm) newp) then D.remove_property dom nm)
          (props_of a0);
        Stdlib.List.iter (fun p -> D.set_property dom p) newp;
        { vn; key; dom; kids; evs }
    | (Ui.N_text _ | Ui.N_html _ | Ui.N_el _ | Ui.N_keyed _), _ -> fresh ()

  and reconcile (dispatch : 'a -> unit) (parent : D.node) (olds : 'a r list) (news : 'a Ui.node list) : 'a r list =
    let olds = Stdlib.Array.of_list olds in
    let used = Stdlib.Array.make (Stdlib.Array.length olds) false in
    let news = Stdlib.Array.of_list news in
    let matched = Stdlib.Array.make (Stdlib.Array.length news) (-1) in
    Stdlib.Array.iteri
      (fun i n ->
        match unkey None n with
        | Some k, _ ->
            let rec find j =
              if j >= Stdlib.Array.length olds then ()
              else if (not used.(j)) && olds.(j).key = Some k then (
                used.(j) <- true;
                matched.(i) <- j)
              else find (j + 1)
            in
            find 0
        | None, _ -> ())
      news;
    Stdlib.Array.iteri
      (fun i n ->
        match unkey None n with
        | None, _ when i < Stdlib.Array.length olds && (not used.(i)) && olds.(i).key = None ->
            used.(i) <- true;
            matched.(i) <- i
        | _ -> ())
      news;
    Stdlib.Array.iteri (fun j o -> if not used.(j) then D.remove parent o.dom) olds;
    let placed =
      Stdlib.Array.mapi
        (fun i n -> if matched.(i) >= 0 then (patch dispatch parent olds.(matched.(i)) n, true) else (create dispatch n, false))
        news
    in
    let rec first_off i =
      if i >= Stdlib.Array.length placed then i
      else
        let r, attached = placed.(i) in
        if attached && i < D.child_count parent && D.nth_child parent i == r.dom then first_off (i + 1) else i
    in
    let start = first_off 0 in
    Stdlib.Array.iteri
      (fun i (r, attached) ->
        if i >= start then (
          if attached then D.remove parent r.dom;
          D.append parent r.dom))
      placed;
    Stdlib.Array.to_list (Stdlib.Array.map fst placed)

  let render (st : 'a t) (n : 'a Ui.node) : unit = st.top <- reconcile st.dispatch st.root st.top [ n ]
end
