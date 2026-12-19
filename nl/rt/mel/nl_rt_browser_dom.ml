(* The browser DOM for Ui_render.Make. Every method the renderer calls is read
   once from its prototype by [capture] and then called through a typed [call] external with the receiver first,
   so a named form (document[name]) or a named control (form[name]) cannot redirect a renderer call. Property
   writes are direct sets; only Document and HTMLFormElement have named properties and the renderer sets none of
   these properties on a form. Nothing here reads [document] or [window] at module initialisation. *)

type node
type event
type target
type fn
type proto
type descriptor
type node_list
type listener = (event -> unit[@u])
type listeners
type weakmap
type form_data
type iterator
type entry
type form_value

(* globals, read only when called: a value external is inlined at its use *)
external document : node = "document"
external document_target : target = "document"
external window_target : target = "window"
external document_proto : proto = "prototype" [@@mel.scope "Document"]
external node_proto : proto = "prototype" [@@mel.scope "Node"]
external element_proto : proto = "prototype" [@@mel.scope "Element"]
external event_target_proto : proto = "prototype" [@@mel.scope "EventTarget"]
external html_element_proto : proto = "prototype" [@@mel.scope "HTMLElement"]
external proto_fn : proto -> string -> fn = "" [@@mel.get_index]
external own_descriptor : proto -> string -> descriptor = "getOwnPropertyDescriptor" [@@mel.scope "Object"]
external descriptor_get : descriptor -> fn = "get" [@@mel.get]

(* the captured methods, one typed call each: fn.call(receiver, args..) *)
external call_create_element : fn -> node -> string -> node = "call" [@@mel.send]
external call_create_text : fn -> node -> string -> node = "call" [@@mel.send]
external call_get_element_by_id : fn -> node -> string -> node Js.Nullable.t = "call" [@@mel.send]
external call_get_body : fn -> node -> node Js.Nullable.t = "call" [@@mel.send]
external call_get_visibility : fn -> node -> string = "call" [@@mel.send]
external call_append : fn -> node -> node -> node = "call" [@@mel.send]
external call_replace : fn -> node -> node -> node -> node = "call" [@@mel.send]
external call_remove : fn -> node -> node -> node = "call" [@@mel.send]
external call_child_nodes : fn -> node -> node_list = "call" [@@mel.send]
external call_set_attribute : fn -> node -> string -> string -> unit = "call" [@@mel.send]
external call_remove_attribute : fn -> node -> string -> unit = "call" [@@mel.send]
external call_add_listener : fn -> target -> string -> listener -> unit = "call" [@@mel.send]
external call_remove_listener : fn -> target -> string -> listener -> unit = "call" [@@mel.send]
external call_focus : fn -> node -> unit = "call" [@@mel.send]

(* every DOM node is an EventTarget *)
external target_of_node : node -> target = "%identity"

(* direct property sets *)
external set_text_content : node -> string -> unit = "textContent" [@@mel.set]
external set_value : node -> string -> unit = "value" [@@mel.set]
external set_checked : node -> bool -> unit = "checked" [@@mel.set]
external set_disabled : node -> bool -> unit = "disabled" [@@mel.set]
external set_selected : node -> bool -> unit = "selected" [@@mel.set]
external set_inner_html_prop : node -> string -> unit = "innerHTML" [@@mel.set]

external node_list_length : node_list -> int = "length" [@@mel.get]
external node_list_item : node_list -> int -> node = "" [@@mel.get_index]

(* node -> {event name: bound listener}, so remove_listener removes the function add_listener added *)
external weakmap_make : unit -> weakmap = "WeakMap" [@@mel.new]
external weakmap_get : weakmap -> node -> listeners Js.Undefined.t = "get" [@@mel.send]
external weakmap_set : weakmap -> node -> listeners -> unit = "set" [@@mel.send]
external listeners_make : unit -> listeners = "" [@@mel.obj]
external listeners_get : listeners -> string -> listener Js.Undefined.t = "" [@@mel.get_index]
external listeners_set : listeners -> string -> listener Js.Undefined.t -> unit = "" [@@mel.set_index]

(* events *)
external event_type : event -> string = "type" [@@mel.get]
external event_key_raw : event -> string Js.Nullable.t = "key" [@@mel.get]
external event_new_value_raw : event -> string Js.Nullable.t = "newValue" [@@mel.get]
external event_target : event -> node = "target" [@@mel.get]
external node_value : node -> string Js.Nullable.t = "value" [@@mel.get]
external prevent_default : event -> unit = "preventDefault" [@@mel.send]
external form_data_make : node -> form_data = "FormData" [@@mel.new]
external form_data_entries : form_data -> iterator = "entries" [@@mel.send]
external entries_array : iterator -> entry array = "from" [@@mel.scope "Array"]
external entry_name : entry -> int -> string = "" [@@mel.get_index]
external entry_value : entry -> int -> form_value = "" [@@mel.get_index]
external form_value_typeof : form_value -> string = "#typeof"
external form_value_string : form_value -> string = "%identity"

type captured = {
  create_element : fn;
  create_text_node : fn;
  get_element_by_id : fn;
  body_get : fn;
  visibility_get : fn;
  append_child : fn;
  replace_child : fn;
  remove_child : fn;
  child_nodes_get : fn;
  set_attribute : fn;
  remove_attribute : fn;
  add_event_listener : fn;
  remove_event_listener : fn;
  focus : fn;
  listeners : weakmap;
}

let captured : captured option ref = ref None

let capture () : unit =
  match !captured with
  | Some _ -> ()
  | None ->
      captured :=
        Some
          {
            create_element = proto_fn document_proto "createElement";
            create_text_node = proto_fn document_proto "createTextNode";
            get_element_by_id = proto_fn document_proto "getElementById";
            body_get = descriptor_get (own_descriptor document_proto "body");
            visibility_get = descriptor_get (own_descriptor document_proto "visibilityState");
            append_child = proto_fn node_proto "appendChild";
            replace_child = proto_fn node_proto "replaceChild";
            remove_child = proto_fn node_proto "removeChild";
            child_nodes_get = descriptor_get (own_descriptor node_proto "childNodes");
            set_attribute = proto_fn element_proto "setAttribute";
            remove_attribute = proto_fn element_proto "removeAttribute";
            add_event_listener = proto_fn event_target_proto "addEventListener";
            remove_event_listener = proto_fn event_target_proto "removeEventListener";
            focus = proto_fn html_element_proto "focus";
            listeners = weakmap_make ();
          }

let c () : captured = match !captured with Some c -> c | None -> failwith "Nl_rt.Browser_dom: capture () was not called"

let to_js = Nl_rt_boundary.to_js
let of_js = Nl_rt_boundary.of_js

(* Ui_render.DOM *)

let create_element (tag : string) : node = call_create_element (c ()).create_element document (to_js tag)
let create_text (s : string) : node = call_create_text (c ()).create_text_node document (to_js s)
let set_text (n : node) (s : string) : unit = set_text_content n (to_js s)
let set_attribute (n : node) (k : string) (v : string) : unit = call_set_attribute (c ()).set_attribute n (to_js k) (to_js v)
let remove_attribute (n : node) (k : string) : unit = call_remove_attribute (c ()).remove_attribute n (to_js k)

let set_property (n : node) (p : Nl_rt_core.Ui.prop) : unit =
  match p with
  | Nl_rt_core.Ui.P_value v -> set_value n (to_js v)
  | Nl_rt_core.Ui.P_checked b -> set_checked n b
  | Nl_rt_core.Ui.P_disabled b -> set_disabled n b
  | Nl_rt_core.Ui.P_selected b -> set_selected n b

let remove_property (n : node) (name : string) : unit =
  match name with "value" -> set_value n "" | "checked" -> set_checked n false | "disabled" -> set_disabled n false | "selected" -> set_selected n false | _ -> ()

let set_inner_html (n : node) (s : string) : unit = set_inner_html_prop n (to_js s)
let append (parent : node) (child : node) : unit = ignore (call_append (c ()).append_child parent child)
let replace (parent : node) ~(old : node) (n : node) : unit = ignore (call_replace (c ()).replace_child parent n old)
let remove (parent : node) (child : node) : unit = ignore (call_remove (c ()).remove_child parent child)

let listen (t : target) (name : string) (f : event -> unit) : listener =
  let l = fun [@u] e -> f e in
  call_add_listener (c ()).add_event_listener t (to_js name) l;
  l

let unlisten (t : target) (name : string) (l : listener) : unit =
  call_remove_listener (c ()).remove_event_listener t (to_js name) l

let table (n : node) : listeners =
  let w = (c ()).listeners in
  match Js.Undefined.toOption (weakmap_get w n) with
  | Some d -> d
  | None ->
      let d = listeners_make () in
      weakmap_set w n d;
      d

let remove_listener (n : node) (name : string) : unit =
  let d = table n in
  match Js.Undefined.toOption (listeners_get d name) with
  | Some l ->
      unlisten (target_of_node n) name l;
      listeners_set d name Js.undefined
  | None -> ()

let add_listener (n : node) (name : string) (f : event -> unit) : unit =
  remove_listener n name;
  listeners_set (table n) name (Js.Undefined.return (listen (target_of_node n) name f))

let add_prevent_default (n : node) (name : string) : unit = add_listener n name prevent_default

let child_count (n : node) : int = node_list_length (call_child_nodes (c ()).child_nodes_get n)
let nth_child (n : node) (i : int) : node = node_list_item (call_child_nodes (c ()).child_nodes_get n) i

let opt_of_js (s : string Js.Nullable.t) : string option = Option.map of_js (Js.Nullable.toOption s)

let event_key (e : event) : string option = opt_of_js (event_key_raw e)
let event_new_value (e : event) : string option = opt_of_js (event_new_value_raw e)

let event_value (e : event) : string =
  let v = if event_type e = "keydown" then event_key_raw e else node_value (event_target e) in
  match opt_of_js v with Some s -> s | None -> ""

let event_fields (e : event) : Nl_rt_core.Ui.form =
  Array.fold_right
    (fun en acc ->
      let v = entry_value en 1 in
      if form_value_typeof v = "string" then (of_js (entry_name en 0), of_js (form_value_string v)) :: acc else acc)
    (entries_array (form_data_entries (form_data_make (event_target e))))
    []

(* for Browser_env *)

let window () : target = window_target
let document_events () : target = document_target
let get_element_by_id (id : string) : node option = Js.Nullable.toOption (call_get_element_by_id (c ()).get_element_by_id document (to_js id))
let body () : node option = Js.Nullable.toOption (call_get_body (c ()).body_get document)
let visible () : bool = call_get_visibility (c ()).visibility_get document = "visible"
let focus (n : node) : unit = call_focus (c ()).focus n
