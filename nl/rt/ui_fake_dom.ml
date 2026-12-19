(* an in-memory DOM for [Ui_render.Make] and the UI test environment. A node is a
   record (text nodes have tag "#text"); [to_html] serialises a node's children with [Ui.to_html]'s
   escaping and void-element rules, attributes in set order, then properties. A listener added by
   [add_prevent_default] only marks the event prevented: [fire] returns [false] for it, as for no listener,
   so [Ui_test] logs "no handler". Stdlib only, every Stdlib module qualified: module mode inlines this file
   inside its own [module Nl_rt].
   The select rule, the parts of HTML's selectedness that matter (HTML 4.10.7 the select
   element, 4.10.10 the option element, 4.10.21.4 constructing the entry list), mirrored by the stub browser: setting
   [selected] true on an option deselects the other options of its select, false asks the select for a reset;
   setting a select's value selects the first option of that value and deselects the rest (no match: none);
   inserting a selected option (or an optgroup bringing one, its last) deselects the others; after an option is
   inserted or removed the select is reset: with none selected, the first non-disabled option is, with several,
   only the last in tree order stays; a disabled option may be selected programmatically; [omitted_fields] names a
   select whose selected option is disabled, or which has none, as form data leaves it out. A select keeps no value
   of its own: its options do. *)

type event = { value : string; fields : Ui.form; mutable prevented : bool } [@@warning "-69"]

type node = {
  nid : int;
  tag : string;
  mutable text : string;
  mutable attrs : (string * string) list;
  mutable props : Ui.prop list;
  mutable inner : string option;
  mutable kids : node list;
  mutable listeners : (string * (event -> unit)) list;
  mutable prevents : string list;
  mutable parent : node option;
}
[@@warning "-69"]

let next_id = ref 0

let fresh (tag : string) (text : string) : node =
  Stdlib.incr next_id;
  { nid = !next_id; tag; text; attrs = []; props = []; inner = None; kids = []; listeners = []; prevents = []; parent = None }

let create_element (tag : string) : node = fresh tag ""

let create_text (s : string) : node = fresh "#text" s

let set_text (n : node) (s : string) : unit = n.text <- s

let set_attribute (n : node) (k : string) (v : string) : unit =
  if Stdlib.List.mem_assoc k n.attrs then n.attrs <- Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) n.attrs
  else n.attrs <- n.attrs @ [ (k, v) ]

let remove_attribute (n : node) (k : string) : unit = n.attrs <- Stdlib.List.filter (fun (k', _) -> k' <> k) n.attrs

let same_prop (a : Ui.prop) (b : Ui.prop) : bool =
  match (a, b) with
  | Ui.P_value _, Ui.P_value _ | Ui.P_checked _, Ui.P_checked _ | Ui.P_disabled _, Ui.P_disabled _ | Ui.P_selected _, Ui.P_selected _ -> true
  | (Ui.P_value _ | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _), _ -> false

let put_prop (n : node) (p : Ui.prop) : unit =
  if Stdlib.List.exists (same_prop p) n.props then n.props <- Stdlib.List.map (fun q -> if same_prop p q then p else q) n.props
  else n.props <- n.props @ [ p ]

let is_disabled (n : node) : bool = Stdlib.List.mem (Ui.P_disabled true) n.props || Stdlib.List.mem_assoc "disabled" n.attrs

let is_selected (n : node) : bool = Stdlib.List.mem (Ui.P_selected true) n.props

let rec text_of (n : node) : string = if n.tag = "#text" then n.text else Stdlib.String.concat "" (Stdlib.List.map text_of n.kids)

let option_value (n : node) : string =
  match Stdlib.List.find_map (fun p -> match p with Ui.P_value v -> Some v | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _ -> None) n.props with
  | Some v -> v
  | None -> ( match Stdlib.List.assoc_opt "value" n.attrs with Some v -> v | None -> text_of n)

let select_at (n : node) : node option =
  if n.tag = "select" then Some n
  else if n.tag = "optgroup" then match n.parent with Some s when s.tag = "select" -> Some s | Some _ | None -> None
  else None

let options (s : node) : node list =
  Stdlib.List.concat_map
    (fun k -> if k.tag = "option" then [ k ] else if k.tag = "optgroup" then Stdlib.List.filter (fun o -> o.tag = "option") k.kids else [])
    s.kids

let pick (s : node) (o : node) : unit = Stdlib.List.iter (fun k -> if k != o && is_selected k then put_prop k (Ui.P_selected false)) (options s)

let reset (s : node) : unit =
  let os = options s in
  match Stdlib.List.rev (Stdlib.List.filter is_selected os) with
  | [] -> ( match Stdlib.List.find_opt (fun o -> not (is_disabled o)) os with Some o -> put_prop o (Ui.P_selected true) | None -> ())
  | last :: _ -> pick s last

let set_property (n : node) (p : Ui.prop) : unit =
  match (p, Stdlib.Option.bind n.parent select_at) with
  | Ui.P_value v, _ when n.tag = "select" ->
      ignore
        (Stdlib.List.fold_left
           (fun found o ->
             let hit = (not found) && option_value o = v in
             if hit then put_prop o (Ui.P_selected true) else if is_selected o then put_prop o (Ui.P_selected false);
             found || hit)
           false (options n))
  | Ui.P_selected b, Some s when n.tag = "option" ->
      put_prop n p;
      if b then pick s n else reset s
  | (Ui.P_value _ | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _), _ -> put_prop n p

let remove_property (n : node) (name : string) : unit =
  if n.tag = "select" && name = "value" then set_property n (Ui.P_value "")
  else if n.tag = "option" && name = "selected" then set_property n (Ui.P_selected false)
  else
    n.props <-
      Stdlib.List.filter
        (fun p ->
          match p with
          | Ui.P_value _ -> name <> "value"
          | Ui.P_checked _ -> name <> "checked"
          | Ui.P_disabled _ -> name <> "disabled"
          | Ui.P_selected _ -> name <> "selected")
        n.props

let set_inner_html (n : node) (s : string) : unit =
  n.inner <- Some s;
  n.kids <- []

let inserted (parent : node) (child : node) : unit =
  child.parent <- Some parent;
  match select_at parent with
  | Some s ->
      let brought = if child.tag = "option" then [ child ] else if child.tag = "optgroup" then options child else [] in
      (match Stdlib.List.rev (Stdlib.List.filter is_selected brought) with last :: _ -> pick s last | [] -> ());
      reset s
  | None -> ()

let removed (parent : node) (child : node) : unit =
  (match child.parent with Some p when p == parent -> child.parent <- None | Some _ | None -> ());
  match select_at parent with Some s -> reset s | None -> ()

let append (parent : node) (child : node) : unit =
  parent.kids <- Stdlib.List.filter (fun k -> k != child) parent.kids @ [ child ];
  inserted parent child

let replace (parent : node) ~(old : node) (n : node) : unit =
  parent.kids <- Stdlib.List.map (fun k -> if k == old then n else k) parent.kids;
  (match old.parent with Some p when p == parent -> old.parent <- None | Some _ | None -> ());
  inserted parent n

let remove (parent : node) (child : node) : unit =
  parent.kids <- Stdlib.List.filter (fun k -> k != child) parent.kids;
  removed parent child

let add_listener (n : node) (name : string) (f : event -> unit) : unit =
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents;
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners @ [ (name, f) ]

let add_prevent_default (n : node) (name : string) : unit =
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners;
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents @ [ name ]

let remove_listener (n : node) (name : string) : unit =
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners;
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents

let child_count (n : node) : int = Stdlib.List.length n.kids

let nth_child (n : node) (i : int) : node = Stdlib.List.nth n.kids i

let event_value (e : event) : string = e.value

let event_fields (e : event) : Ui.form = e.fields

let prevent_default (e : event) : unit = e.prevented <- true

let to_html (n : node) : string =
  let b = Stdlib.Buffer.create 256 in
  let pair k v = Stdlib.Buffer.add_string b (" " ^ k ^ "=\"" ^ Ui.escape_html v ^ "\"") in
  let add_prop (p : Ui.prop) =
    match p with
    | Ui.P_value v -> pair "value" v
    | Ui.P_checked true -> Stdlib.Buffer.add_string b " checked"
    | Ui.P_disabled true -> Stdlib.Buffer.add_string b " disabled"
    | Ui.P_selected true -> Stdlib.Buffer.add_string b " selected"
    | Ui.P_checked false | Ui.P_disabled false | Ui.P_selected false -> ()
  in
  let rec go (k : node) =
    if k.tag = "#text" then Stdlib.Buffer.add_string b (Ui.escape_html k.text)
    else (
      Stdlib.Buffer.add_string b ("<" ^ k.tag);
      Stdlib.List.iter (fun (a, v) -> pair a v) k.attrs;
      Stdlib.List.iter add_prop k.props;
      Stdlib.Buffer.add_char b '>';
      match k.inner with
      | Some s -> Stdlib.Buffer.add_string b (s ^ "</" ^ k.tag ^ ">")
      | None ->
          if not (Ui.void_element k.tag) then (
            Stdlib.List.iter go k.kids;
            Stdlib.Buffer.add_string b ("</" ^ k.tag ^ ">")))
  in
  Stdlib.List.iter go n.kids;
  Stdlib.Buffer.contents b

let rec find_by_id (n : node) (id : string) : node option =
  if Stdlib.List.assoc_opt "id" n.attrs = Some id then Some n
  else Stdlib.List.fold_left (fun acc k -> match acc with Some _ -> acc | None -> find_by_id k id) None n.kids

let fire (n : node) (name : string) (e : event) : bool =
  match Stdlib.List.assoc_opt name n.listeners with
  | Some f ->
      f e;
      true
  | None ->
      if Stdlib.List.mem name n.prevents then e.prevented <- true;
      false

let node_id (n : node) : int = n.nid

let rec ancestor_ids (n : node) : int list = match n.parent with Some p -> p.nid :: ancestor_ids p | None -> []

(* the first ancestor of [n] with a click listener whose id is in [among] (the pressed node's
   ancestors: so the nearest common ancestor) *)
let rec find_click_ancestor (among : int list) (n : node) : node option =
  match n.parent with
  | Some p when Stdlib.List.mem_assoc "click" p.listeners && Stdlib.List.mem p.nid among -> Some p
  | Some p -> find_click_ancestor among p
  | None -> None

let label (n : node) : string = match Stdlib.List.assoc_opt "id" n.attrs with Some id -> n.tag ^ "#" ^ id | None -> n.tag

let rec count (n : node) : int = Stdlib.List.fold_left (fun acc k -> acc + 1 + count k) 0 n.kids

let rec omitted_fields (n : node) : string list =
  let own =
    match Stdlib.List.assoc_opt "name" n.attrs with
    | Some name when n.tag = "select" && not (Stdlib.List.exists (fun o -> is_selected o && not (is_disabled o)) (options n)) -> [ name ]
    | Some _ | None -> []
  in
  own @ Stdlib.List.concat_map omitted_fields n.kids

let is_select (n : node) : bool = n.tag = "select"

let has_option (n : node) (v : string) : bool = n.tag = "select" && Stdlib.List.exists (fun o -> option_value o = v && not (is_disabled o)) (options n)
