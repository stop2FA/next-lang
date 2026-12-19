(* Nl_rt.Ui, the pure algebra: keyed slots, fx and sub data, fetch classification, nodes and to_html *)
module U = Nl_rt.Ui
module O = Nl_rt.Outcome

let show_list l = "[" ^ String.concat "; " l ^ "]"

let rec show_err = function
  | U.Offline -> "Offline"
  | U.Network m -> "Network " ^ m
  | U.Lost m -> "Lost " ^ m
  | U.Timeout n -> "Timeout " ^ string_of_int n
  | U.Decode m -> "Decode " ^ m
  | U.In_doubt e -> "In_doubt (" ^ show_err e ^ ")"

let show_so = function None -> "None" | Some s -> "Some " ^ s

let show_slot = function
  | U.Idle -> "Idle"
  | U.Loading (k, p) -> Printf.sprintf "Loading (%d, %s)" k (show_so p)
  | U.Ready (k, r) -> Printf.sprintf "Ready (%d, %s)" k r
  | U.Failed (k, e, p) -> Printf.sprintf "Failed (%d, %s, %s)" k (show_err e) (show_so p)

let show_reply = function
  | U.Reply r -> "Reply " ^ string_of_int (U.status_of r)
  | U.Reply_refused e -> "Reply_refused " ^ show_err e
  | U.Reply_unknown e -> "Reply_unknown " ^ show_err e

let resp ?(status = 200) body = U.make_response status [ ("Content-Type", "text/plain") ] body
let r = U.request "/x"
let on _ (o : (U.response, U.error) O.t) = o

(* the key, supersedes and from_load of a fetch effect, None for anything else; the key is existential
   in [Fx_fetch], an int in every fetch built here *)
let fetch_of (fx : (U.response, U.error) O.t U.fx) : (int * int option * bool) option =
  match fx with
  | U.Fx_fetch f -> Some (Obj.magic f.key, Obj.magic f.supersedes, f.from_load)
  | _ -> None

let show_fetch = function
  | None -> "no fetch"
  | Some (k, s, l) -> Printf.sprintf "fetch %d %s %b" k (match s with None -> "None" | Some n -> "Some " ^ string_of_int n) l

(* Ui_render.Make over Ui_fake_dom *)
module F = Nl_rt.Ui_fake_dom
module R = Nl_rt.Ui_render.Make (F)

(* a root, its renderer, and the actions dispatched so far, oldest first *)
let mounted () =
  let root = F.create_element "div" in
  let got = ref [] in
  let r = R.mount root (fun a -> got := a :: !got) in
  (root, r, fun () -> List.rev !got)

let nth n i = F.nth_child n i
let ev ?(value = "") ?(fields = []) () : F.event = { F.value; fields; prevented = false }
let by_id root i = match F.find_by_id root i with Some n -> n | None -> failwith ("no #" ^ i)

let render_tests () =
  Run.register "ui-render: first render" (fun () ->
    let root, r, _ = mounted () in
    let t =
      U.el "div" [ U.id "app"; U.class_ "a&b" ]
        [ U.el "p" [ U.attr "title" "x\"y" ] [ U.text "<hi> 'there'" ];
          U.el "input" [ U.attr "type" "text"; U.value "v&"; U.checked true; U.disabled false; U.on_input (fun s -> s) ] [];
          U.html "<b>raw</b>";
          U.el "ul" [] [ U.el "li" [] [ U.el "em" [] [ U.text "deep" ] ]; U.el "br" [] [] ] ]
    in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    Run.eq (F.child_count root) 1;
    Run.eq (F.count root) 10);
  Run.register "ui-render: update keeps nodes" (fun () ->
    let root, r, _ = mounted () in
    let li s = U.el "li" [] [ U.text s ] in
    R.render r (U.el "ul" [] [ li "a"; li "b" ]);
    let ul = nth root 0 in
    let id0 = F.node_id (nth ul 0) and id1 = F.node_id (nth ul 1) and t1 = F.node_id (nth (nth ul 1) 0) in
    R.render r (U.el "ul" [] [ li "a"; li "c" ]);
    Run.eq (F.node_id (nth root 0)) (F.node_id ul);
    Run.eq (F.node_id (nth ul 0)) id0;
    Run.eq (F.node_id (nth ul 1)) id1;
    Run.eq (F.node_id (nth (nth ul 1) 0)) t1;
    Run.eq ~show:Fun.id (nth (nth ul 1) 0).F.text "c";
    Run.eq ~show:Fun.id (F.to_html root) "<ul><li>a</li><li>c</li></ul>";
    (* shrinking and growing *)
    R.render r (U.el "ul" [] [ li "a" ]);
    Run.eq (F.child_count ul) 1;
    R.render r (U.el "ul" [] [ li "a"; li "b"; li "d" ]);
    Run.eq ~show:Fun.id (F.to_html root) "<ul><li>a</li><li>b</li><li>d</li></ul>";
    Run.eq (F.node_id (nth ul 0)) id0);
  Run.register "ui-render: replace on tag change" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "section" [] [ U.el "p" [] [ U.text "x" ] ]);
    let p = F.node_id (nth (nth root 0) 0) in
    R.render r (U.el "section" [] [ U.el "div" [] [ U.text "x" ] ]);
    let d = nth (nth root 0) 0 in
    Run.eq (F.node_id d <> p) true;
    Run.eq ~show:Fun.id d.F.tag "div";
    Run.eq ~show:Fun.id (F.to_html root) "<section><div>x</div></section>";
    (* a kind change: text to element to html and back *)
    R.render r (U.el "section" [] [ U.text "t" ]);
    Run.eq ~show:Fun.id (F.to_html root) "<section>t</section>";
    R.render r (U.el "section" [] [ U.html "<i>h</i>" ]);
    Run.eq ~show:Fun.id (F.to_html root) "<section><span><i>h</i></span></section>";
    R.render r (U.el "section" [] [ U.html "<i>g</i>" ]);
    Run.eq ~show:Fun.id (F.to_html root) "<section><span><i>g</i></span></section>";
    R.render r (U.el "section" [] [ U.el "span" [] [ U.text "s" ] ]);
    Run.eq ~show:Fun.id (F.to_html root) "<section><span>s</span></section>";
    Run.eq ((nth (nth root 0) 0).F.inner) None);
  Run.register "ui-render: attributes removed" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "p" [ U.class_ "x"; U.id "y"; U.disabled true ] []);
    let p = nth root 0 in
    Run.eq (F.is_disabled p) true;
    R.render r (U.el "p" [ U.id "y" ] []);
    Run.eq (nth root 0 == p) true;
    Run.eq (List.mem_assoc "class" p.F.attrs) false;
    Run.eq p.F.attrs [ ("id", "y") ];
    Run.eq (F.is_disabled p) false;
    R.render r (U.el "p" [ U.id "z"; U.class_ "w" ] []);
    Run.eq p.F.attrs [ ("id", "z"); ("class", "w") ]);
  Run.register "ui-render: value drop" (fun () ->
    let root, r, _ = mounted () in
    let t = U.el "input" [ U.value "x"; U.checked true; U.disabled true ] [] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    let input = nth root 0 in
    let t = U.el "input" [ U.checked true ] [] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    Run.eq (F.is_disabled input) false;
    let t = U.el "input" [] [] in
    R.render r t;
    Run.eq (nth root 0 == input) true;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    Run.eq ~show:Fun.id (F.to_html root) "<input>";
    Run.eq input.F.props []);
  Run.register "ui-render: listeners rebound" (fun () ->
    let root, r, got = mounted () in
    R.render r (U.el "button" [ U.id "b"; U.on_click 1 ] [ U.text "go" ]);
    R.render r (U.el "button" [ U.id "b"; U.on_click 2 ] [ U.text "go" ]);
    Run.eq (F.fire (by_id root "b") "click" (ev ())) true;
    Run.eq ~show:(fun l -> String.concat "," (List.map string_of_int l)) (got ()) [ 2 ];
    (* a removed handler is gone *)
    R.render r (U.el "button" [ U.id "b" ] [ U.text "go" ]);
    Run.eq (F.fire (by_id root "b") "click" (ev ())) false;
    Run.eq (got ()) [ 2 ]);
  Run.register "ui-render: input and submit" (fun () ->
    let root, r, got = mounted () in
    let view =
      U.el "form" [ U.id "f"; U.on_submit (fun fs -> "submit:" ^ String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ v) fs)) ]
        [ U.el "input" [ U.id "i"; U.on_input (fun s -> "input:" ^ s); U.on_change (fun s -> "change:" ^ s); U.on_key_down (fun k -> "key:" ^ k) ] [] ]
    in
    R.render r view;
    Run.eq (F.fire (by_id root "i") "input" (ev ~value:"hé" ())) true;
    Run.eq (F.fire (by_id root "i") "change" (ev ~value:"c" ())) true;
    Run.eq (F.fire (by_id root "i") "keydown" (ev ~value:"Enter" ())) true;
    let e = ev ~fields:[ ("a", "1"); ("b", "2") ] () in
    Run.eq (F.fire (by_id root "f") "submit" e) true;
    Run.eq e.F.prevented true;
    Run.eq ~show:(String.concat "|") (got ()) [ "input:hé"; "change:c"; "key:Enter"; "submit:a=1&b=2" ];
    (* a click with no handler *)
    Run.eq (F.fire (by_id root "i") "click" (ev ())) false);
  (* a native submit would put every named field in the URL, so a form always prevents it;
     that prevent-only listener reports no handler ([fire] is false) *)
  Run.register "ui-render: a form without on-submit is prevented" (fun () ->
    let root, r, got = mounted () in
    R.render r (U.el "form" [ U.id "f" ] [ U.el "input" [ U.attr "name" "q" ] [] ]);
    let e = ev () in
    Run.eq (F.fire (by_id root "f") "submit" e) false;
    Run.eq e.F.prevented true;
    Run.eq (got ()) [];
    (* a re-render with a handler: one listener, one dispatch *)
    R.render r (U.el "form" [ U.id "f"; U.on_submit (fun _ -> 7) ] [ U.el "input" [ U.attr "name" "q" ] [] ]);
    let e = ev () in
    Run.eq (F.fire (by_id root "f") "submit" e) true;
    Run.eq e.F.prevented true;
    Run.eq (got ()) [ 7 ];
    (* and back to no handler: still prevented, nothing more dispatched *)
    R.render r (U.el "form" [ U.id "f" ] []);
    let e = ev () in
    Run.eq (F.fire (by_id root "f") "submit" e) false;
    Run.eq e.F.prevented true;
    Run.eq (got ()) [ 7 ];
    (* only forms: a div has no submit listener *)
    R.render r (U.el "div" [ U.id "d" ] []);
    Run.eq (F.fire (by_id root "d") "submit" (ev ())) false);
  Run.register "ui-render: keyed reorder" (fun () ->
    let root, r, _ = mounted () in
    let item k = U.keyed k (U.el "li" [ U.data "k" k ] [ U.text k ]) in
    R.render r (U.el "ul" [] [ item "a"; item "b"; item "c" ]);
    let ul = nth root 0 in
    let ids () = List.init (F.child_count ul) (fun i -> F.node_id (nth ul i)) in
    let before = ids () in
    let t = U.el "ul" [] [ item "c"; item "a"; item "b" ] in
    R.render r t;
    Run.eq (ids ()) [ List.nth before 2; List.nth before 0; List.nth before 1 ];
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    (* a new key is created, a gone key removed, the rest kept *)
    let t = U.el "ul" [] [ item "b"; item "d"; item "c" ] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    let now = ids () in
    Run.eq (List.nth now 0, List.nth now 2) (List.nth before 1, List.nth before 2);
    Run.eq (List.mem (List.nth now 1) before) false);
  Run.register "ui-render: keyed duplicates" (fun () ->
    let root, r, _ = mounted () in
    let item k s = U.keyed k (U.el "li" [] [ U.text s ]) in
    R.render r (U.el "ul" [] [ item "a" "1"; item "a" "2"; item "b" "3" ]);
    let t = U.el "ul" [] [ item "b" "3"; item "a" "1"; item "a" "2" ] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    Run.eq (F.child_count (nth root 0)) 3;
    (* more duplicates than before, then fewer, mixed with unkeyed children *)
    let t = U.el "ul" [] [ item "a" "x"; U.el "li" [] [ U.text "u" ]; item "a" "y"; item "a" "z"; item "b" "w" ] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    let t = U.el "ul" [] [ item "a" "q"; U.el "li" [] [ U.text "v" ] ] in
    R.render r t;
    Run.eq ~show:Fun.id (F.to_html root) (U.to_html t);
    Run.eq (F.child_count (nth root 0)) 2;
    Run.eq (F.count root) 5);
  Run.register "ui-render: fake to_html matches" (fun () ->
    let trees =
      [ U.el "p" [] [ U.el "img" [ U.src "/a.png"; U.attr "alt" "a" ] []; U.el "br" [] []; U.el "input" [ U.value "x"; U.disabled true ] [] ];
        U.el "a" [ U.href "/q?a=1&b=<2>"; U.attr "title" "\"it's\"" ] [ U.text "a & b" ];
        U.el "div" [] [ U.html "<script>x</script><b>&amp;</b>"; U.text "<" ];
        U.el "ol" [] [ U.keyed "1" (U.el "li" [] [ U.text "one" ]); U.keyed "2" (U.text "two"); U.keyed "3" (U.html "<i>3</i>") ];
        U.el "main" [ U.class_ "m" ] [ U.el "section" [] [ U.el "article" [] [ U.el "h1" [] [ U.text "t" ]; U.el "p" [] [] ] ] ];
        U.el "div" [] [] ]
    in
    List.iter
      (fun t ->
        let root, r, _ = mounted () in
        R.render r t;
        Run.eq ~show:Fun.id (F.to_html root) (U.to_html t))
      trees;
    (* the same trees in sequence on one root, each an update of the last *)
    let root, r, _ = mounted () in
    List.iter (fun t -> R.render r t; Run.eq ~show:Fun.id (F.to_html root) (U.to_html t)) (trees @ List.rev trees);
    (* a repeated attribute or property keeps its first position and its last value, and
       attributes print before properties, in both *)
    List.iter
      (fun (t, want) ->
        let root, r, _ = mounted () in
        R.render r t;
        Run.eq ~show:Fun.id (U.to_html t) want;
        Run.eq ~show:Fun.id (F.to_html root) want)
      [ (U.el "p" [ U.attr "title" "a"; U.attr "lang" "en"; U.attr "title" "b" ] [], {|<p title="b" lang="en"></p>|});
        (U.el "p" [ U.class_ "a"; U.class_ "b" ] [], {|<p class="b"></p>|});
        (U.el "input" [ U.value "v"; U.attr "type" "text" ] [], {|<input type="text" value="v">|});
        (U.el "input" [ U.value "a"; U.disabled true; U.value "b" ] [], {|<input value="b" disabled>|});
        (U.el "input" [ U.checked true; U.checked false ] [], {|<input>|}) ])

(* Ui_runtime.Make over Ui_test_env, through Nl_rt.Ui_test *)
module T = Nl_rt.Ui_test

type rw = { n : int; a : (int, int) U.slot; b : (int, int) U.slot; ticks : float list; running : bool; got : string list }

type act =
  | Inc
  | Load of int
  | Loaded of int * (U.response, U.error) O.t
  | Tick of float
  | Load_b of int
  | Loaded_b of int * (U.response, U.error) O.t
  | Stop
  | Got of string
  | Twice
  | Chain
  | Loop

let w0 = { n = 0; a = U.Idle; b = U.Idle; ticks = []; running = true; got = [] }
let nreq k = U.request ("/n?k=" ^ string_of_int k)
let decode r = match int_of_string_opt (U.body_of r) with Some n -> Ok n | None -> Error "not a number"

let show_o = function
  | O.Done r -> "Done " ^ U.body_of r
  | O.Refused e -> "Refused " ^ show_err e
  | O.Unknown e -> "Unknown " ^ show_err e

let rupdate w = function
  | Inc -> ({ w with n = w.n + 1 }, [])
  | Load k ->
      let a, fx = U.load w.a k (nreq k) (fun k o -> Loaded (k, o)) in
      ({ w with a }, [ fx ])
  | Loaded (k, o) -> ({ w with a = U.settle w.a k o decode; got = w.got @ [ Printf.sprintf "a %d %s" k (show_o o) ] }, [])
  | Load_b k ->
      let b, fx = U.load w.b k (nreq k) (fun k o -> Loaded_b (k, o)) in
      ({ w with b }, [ fx ])
  | Loaded_b (k, o) -> ({ w with b = U.settle w.b k o decode; got = w.got @ [ Printf.sprintf "b %d %s" k (show_o o) ] }, [])
  | Tick f -> ({ w with ticks = w.ticks @ [ f ] }, [])
  | Stop -> ({ w with running = false }, [])
  | Got s -> ({ w with got = w.got @ [ s ] }, if s = "chain" then [ U.delay 0 (Got "chained") ] else [])
  | Twice -> (w, [ U.delay 0 (Got "first"); U.batch [ U.delay 0 (Got "second") ] ])
  | Chain -> (w, [ U.delay 0 (Got "chain") ])
  | Loop -> ({ w with n = w.n + 1 }, [ U.delay 0 Loop ])

let rview w = U.el "div" [] [ U.text (string_of_int w.n) ]

let rprog ?(init = []) ?(subs = fun _ -> []) ?(view = rview) () =
  U.make ~init:(fun () -> (w0, init)) ~update:rupdate ~view ~subs

let show_slot' s = show_slot (match s with U.Ready (k, r) -> U.Ready (k, string_of_int r) | U.Idle -> U.Idle | U.Loading (k, p) -> U.Loading (k, Option.map string_of_int p) | U.Failed (k, e, p) -> U.Failed (k, e, Option.map string_of_int p))
let show_pending l = show_list (List.map (fun (n, s) -> Printf.sprintf "(%d, %s)" n s) l)
let has_line t l = if not (List.mem l (T.log t)) then failwith (Printf.sprintf "log has no %S: %s" l (show_list (T.log t)))
let no_line t l = if List.mem l (T.log t) then failwith (Printf.sprintf "log has %S" l)
let got t = (T.world t).got
let show_floats l = show_list (List.map (Printf.sprintf "%.1f") l)

(* selected, Ui.select, properties after children, the select rule *)
let count_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i acc = if i + n > h then acc else go (i + 1) (if String.sub hay i n = needle then acc + 1 else acc) in
  go 0 0

let opt v = U.el "option" [ U.value v ] [ U.text v ]
let selection sel = List.map F.is_selected (F.options sel)
let show_bools l = show_list (List.map string_of_bool l)

type sw = { status : string option; picked : string list; saved : string list }

let select_tests () =
  Run.register "ui-render: value after children" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "select" [ U.value "b" ] [ opt "a"; opt "b" ]);
    let sel = nth root 0 in
    Run.eq ~show:show_bools (selection sel) [ false; true ];
    R.render r (U.el "select" [ U.value "c" ] [ opt "a"; opt "b"; opt "c" ]);
    Run.eq (nth root 0 == sel) true;
    Run.eq ~show:show_bools (selection sel) [ false; false; true ];
    Run.eq ~show:Fun.id (F.to_html root) {|<select><option value="a">a</option><option value="b">b</option><option value="c" selected>c</option></select>|});
  Run.register "ui-render: select no match" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "select" [ U.value "zz" ] [ opt "a"; opt "b" ]);
    let sel = nth root 0 in
    Run.eq ~show:show_bools (selection sel) [ false; false ];
    Run.eq (count_sub (F.to_html root) " selected") 0;
    (* the value moves to a match, then the value property goes: as the browser's value = "", nothing *)
    R.render r (U.el "select" [ U.value "a" ] [ opt "a"; opt "b" ]);
    Run.eq ~show:show_bools (selection sel) [ true; false ];
    R.render r (U.el "select" [] [ opt "a"; opt "b" ]);
    Run.eq ~show:show_bools (selection sel) [ false; false ]);
  Run.register "ui-render: select first non-disabled on insertion" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "select" [] [ U.el "option" [ U.value "x"; U.disabled true ] [ U.text "x" ]; opt "a"; opt "b" ]);
    let sel = nth root 0 in
    Run.eq ~show:show_bools (selection sel) [ false; true; false ];
    (* selected true deselects the others; an option without a value attribute or property has its text as value *)
    R.render r (U.el "select" [] [ U.el "option" [ U.value "x"; U.disabled true ] [ U.text "x" ]; opt "a"; U.el "option" [ U.selected true ] [ U.text "b" ] ]);
    Run.eq ~show:show_bools (selection sel) [ false; false; true ];
    Run.eq ~show:Fun.id (F.option_value (List.nth (F.options sel) 2)) "b";
    (* a selected option inserted later wins; removing it resets to the first non-disabled *)
    R.render r (U.el "select" [] [ opt "a"; U.el "option" [ U.value "c"; U.selected true ] [ U.text "c" ] ]);
    Run.eq ~show:show_bools (selection sel) [ false; true ];
    R.render r (U.el "select" [] [ opt "a" ]);
    Run.eq ~show:show_bools (selection sel) [ true ]);
  (* several selected options, an optgroup bringing one in: the last in tree order wins *)
  Run.register "ui-render: select several selected, the last wins" (fun () ->
    let sopt v = U.el "option" [ U.value v; U.selected true ] [ U.text v ] in
    let tree = U.el "select" [] [ sopt "a"; U.el "optgroup" [ U.attr "label" "g" ] [ opt "x"; sopt "b" ]; opt "c" ] in
    let root, r, _ = mounted () in
    R.render r tree;
    let sel = nth root 0 in
    Run.eq ~show:show_bools (selection sel) [ false; false; true; false ];
    Run.eq (count_sub (F.to_html root) " selected") 1;
    (* the same tree as a patch of a select with none selected, then an optgroup with two selected *)
    let root, r, _ = mounted () in
    R.render r (U.el "select" [] [ opt "a"; U.el "optgroup" [] [ opt "x"; opt "b" ]; opt "c" ]);
    R.render r tree;
    Run.eq ~show:show_bools (selection (nth root 0)) [ false; false; true; false ];
    let root, r, _ = mounted () in
    R.render r (U.el "select" [] [ opt "a"; U.el "optgroup" [] [ sopt "x"; sopt "b" ] ]);
    Run.eq ~show:show_bools (selection (nth root 0)) [ false; false; true ];
    Run.eq (count_sub (F.to_html root) " selected") 1);
  (* selected dropped from an option that stays: the select falls back by the rule *)
  Run.register "ui-render: selected removed from a kept option" (fun () ->
    let root, r, _ = mounted () in
    R.render r (U.el "select" [] [ opt "a"; U.el "option" [ U.value "b"; U.selected true ] [ U.text "b" ] ]);
    let sel = nth root 0 in
    Run.eq ~show:show_bools (selection sel) [ false; true ];
    R.render r (U.el "select" [] [ opt "a"; opt "b" ]);
    Run.eq (nth root 0 == sel) true;
    Run.eq ~show:show_bools (selection sel) [ true; false ];
    (* the first non-disabled option, past a disabled one *)
    let x = U.el "option" [ U.value "x"; U.disabled true ] [ U.text "x" ] in
    R.render r (U.el "select" [] [ x; opt "a"; U.el "option" [ U.value "b"; U.selected true ] [ U.text "b" ] ]);
    Run.eq ~show:show_bools (selection sel) [ false; false; true ];
    R.render r (U.el "select" [] [ x; opt "a"; opt "b" ]);
    Run.eq ~show:show_bools (selection sel) [ false; true; false ];
    (* with a value on the select, the value match *)
    R.render r (U.el "select" [] [ x; opt "a"; U.el "option" [ U.value "b"; U.selected true ] [ U.text "b" ] ]);
    R.render r (U.el "select" [ U.value "x" ] [ x; opt "a"; opt "b" ]);
    Run.eq ~show:show_bools (selection sel) [ true; false; false ]);
  Run.register "ui-render: Ui.select" (fun () ->
    let opts = [ ("a", "A"); ("b", "B") ] in
    let t cur = U.select [ U.id "s" ] "choose" opts cur in
    let placeholder = {|<option value="" selected disabled>choose</option>|} in
    List.iter
      (fun (cur, want) ->
        let tree = t cur in
        let root, r, _ = mounted () in
        R.render r tree;
        let sel = nth root 0 in
        Run.eq ~show:show_bools (selection sel) want;
        Run.eq ~show:Fun.id (F.to_html root) (U.to_html tree);
        Run.eq (count_sub (U.to_html tree) " selected") 1;
        let p = List.hd (F.options sel) in
        Run.eq (F.is_disabled p, F.option_value p) (true, "");
        Run.eq (count_sub (U.to_html tree) placeholder) (if List.hd want then 1 else 0))
      [ (None, [ true; false; false ]); (Some "b", [ false; false; true ]); (Some "zz", [ true; false; false ]); (Some "", [ true; false; false ]) ];
    Run.eq ~show:Fun.id (U.to_html (t (Some "b")))
      {|<select id="s"><option value="" disabled>choose</option><option value="a">A</option><option value="b" selected>B</option></select>|};
    (* the same values as updates of one root *)
    let root, r, _ = mounted () in
    List.iter
      (fun cur ->
        R.render r (t cur);
        Run.eq ~show:Fun.id (F.to_html root) (U.to_html (t cur));
        Run.eq (count_sub (F.to_html root) " selected") 1)
      [ None; Some "b"; Some "a"; Some "zz"; Some "b"; None ];
    (* "" is the placeholder's: an option of value "" is shadowed, Some "" is as None, and the fake DOM
       and to_html agree *)
    List.iter
      (fun cur ->
        let tree = U.select [] "pick" [ ("", "none"); ("a", "A") ] cur in
        let root, r, _ = mounted () in
        R.render r tree;
        Run.eq ~show:Fun.id (F.to_html root) (U.to_html tree);
        Run.contains (U.to_html tree) {|<option value="" selected disabled>pick</option><option value="">none</option>|})
      [ Some ""; None ];
    (* a duplicate value: only the first is selected *)
    Run.eq (count_sub (U.to_html (U.select [] "p" [ ("a", "1"); ("a", "2") ] (Some "a"))) " selected") 1);
  let sprog status =
    U.make
      ~init:(fun () -> ({ status; picked = []; saved = [] }, []))
      ~update:(fun w a ->
        match a with
        | `Pick v -> ({ w with status = Some v; picked = w.picked @ [ v ] }, [])
        | `Save f -> ({ w with saved = w.saved @ [ show_so (U.field_opt f "status") ] }, []))
      ~view:(fun w ->
        U.el "form" [ U.id "f"; U.on_submit (fun f -> `Save f) ]
          [ U.select [ U.id "s"; U.attr "name" "status"; U.on_change (fun v -> `Pick v) ] "choose" [ ("a", "A"); ("b", "B"); ("c", "C") ] w.status ])
      ~subs:(fun _ -> [])
  in
  Run.register "ui-test: Ui.Test.select fires change with the value" (fun () ->
    let t = T.start (sprog (Some "b")) in
    Run.contains (T.html t) {|<option value="b" selected>B</option>|};
    let t = T.select t "s" "c" in
    Run.eq ~show:show_list (T.world t).picked [ "c" ];
    Run.contains (T.html t) {|<option value="c" selected>C</option>|};
    Run.eq (count_sub (T.html t) " selected") 1;
    (* the placeholder is disabled and so is no option a user can pick; nor is a missing one *)
    let t = T.select t "s" "" in
    let t = T.select t "s" "zz" in
    let t = T.select t "nope" "a" in
    has_line t "select #s: no option \"\"";
    has_line t "select #s: no option \"zz\"";
    has_line t "select #nope: no element";
    (* an element that is not a select *)
    let t = T.select t "f" "a" in
    has_line t "select #f: not a select";
    Run.eq ~show:show_list (T.world t).picked [ "c" ]);
  Run.register "ui-test: placeholder omitted from form data" (fun () ->
    let t = T.start (sprog None) in
    Run.contains (T.html t) {|<option value="" selected disabled>choose</option>|};
    let t = T.submit t "f" [ ("status", ""); ("other", "x") ] in
    Run.eq ~show:show_list (T.world t).saved [ "None" ];
    let t = T.select t "s" "a" in
    let t = T.submit t "f" [ ("status", "a") ] in
    Run.eq ~show:show_list (T.world t).saved [ "None"; "Some a" ];
    (* a named select with nothing selected is omitted too, and an unnamed one names nothing *)
    let root, r, _ = mounted () in
    R.render r (U.el "form" [] [ U.el "select" [ U.attr "name" "n"; U.value "zz" ] [ opt "a" ]; U.el "select" [ U.value "zz" ] [ opt "a" ] ]);
    Run.eq ~show:show_list (F.omitted_fields root) [ "n" ];
    let root, r, _ = mounted () in
    R.render r (U.el "form" [] [ U.el "select" [ U.attr "name" "n" ] [ opt "a" ] ]);
    Run.eq ~show:show_list (F.omitted_fields root) [])

let runtime_tests () =
  Run.register "ui-runtime: init effects" (fun () ->
    let t = T.start (rprog ~init:[ U.delay 0 Inc ] ()) in
    Run.eq (T.world t).n 0;
    let t = T.tick t 0 in
    Run.eq (T.world t).n 1;
    has_line t "delay 0";
    (* the view rendered at start, then after the step *)
    Run.eq ~show:Fun.id (T.html t) "<div>1</div>");
  Run.register "ui-runtime: step order" (fun () ->
    let t = T.start (rprog ()) in
    Run.eq ~show:Fun.id (T.html t) "<div>0</div>";
    let t = T.send t Inc in
    Run.eq ~show:Fun.id (T.html t) "<div>1</div>";
    Run.contains (T.html t) "1");
  Run.register "ui-runtime: double load" (fun () ->
    let t = T.start (rprog ()) in
    let t = T.send t (Load 1) in
    let t = T.send t (Load 1) in
    Run.eq ~show:show_pending (T.pending t) [ (1, "GET /n?k=1") ];
    has_line t "fetch #1 GET /n?k=1";
    no_line t "fetch #2 GET /n?k=1");
  Run.register "ui-runtime: supersede" (fun () ->
    let t = T.start (rprog ()) in
    let t = T.send t (Load 1) in
    let t = T.send t (Load 2) in
    Run.eq ~show:show_pending (T.pending t) [ (2, "GET /n?k=2") ];
    has_line t "abort #1 (superseded)";
    (* the abort dispatched Loaded (1, Unknown (Lost "superseded")); settle on Loading (2, _) dropped it *)
    Run.eq ~show:show_list (got t) [ "a 1 Unknown Lost superseded" ];
    Run.eq ~show:show_slot' (T.world t).a (U.Loading (2, None));
    let before = T.world t in
    let t = T.respond t 1 (O.Done (T.response 200 "5")) in
    has_line t "dropped stale key #1";
    if T.world t != before then failwith "a stale respond changed the world";
    let t = T.respond t 2 (O.Done (T.response 200 "7")) in
    Run.eq ~show:show_slot' (T.world t).a (U.Ready (2, 7));
    Run.eq ~show:show_pending (T.pending t) []);
  Run.register "ui-runtime: supersede collision" (fun () ->
    let t = T.start (rprog ()) in
    let t = T.send t (Load_b 1) in
    let t = T.send t (Load 1) in
    Run.eq ~show:show_pending (T.pending t) [ (1, "GET /n?k=1"); (2, "GET /n?k=1") ];
    let t = T.send t (Load 2) in
    has_line t "abort #1 (superseded)";
    has_line t "abort #2 (superseded)";
    Run.eq ~show:show_slot' (T.world t).a (U.Loading (2, None));
    Run.eq ~show:show_slot' (T.world t).b (U.Failed (1, U.In_doubt (U.Lost "superseded"), None));
    Run.eq ~show:show_pending (T.pending t) [ (3, "GET /n?k=2") ];
    (* only a load-issued fetch with the same key, method and path is aborted: #1 is not load-issued, #2 is a
       POST, #3 is at /m; #4 (GET /n, key 1) is the one the key-2 load at GET /n?k=2 supersedes *)
    let set w i s = List.mapi (fun j x -> if j = i then s else x) w in
    let p =
      U.make ~init:(fun () -> ([ U.Idle; U.Idle; U.Idle ], []))
        ~update:(fun w a ->
          match a with
          | `F (k, req) -> (w, [ U.fetch k req (fun _ _ -> `Ignore) ])
          | `L (i, k, req) ->
              let s, fx = U.load (List.nth w i) k req (fun k o -> `S (i, k, o)) in
              (set w i s, [ fx ])
          | `S (i, k, o) -> (set w i (U.settle (List.nth w i) k o decode), [])
          | `Ignore -> (w, []))
        ~view:(fun _ -> U.text "") ~subs:(fun _ -> [])
    in
    let t = T.start p in
    let t =
      List.fold_left T.send t
        [ `F (1, nreq 1); `L (0, 1, U.with_method U.Post (nreq 1)); `L (1, 1, U.request "/m?k=1"); `L (2, 1, nreq 1); `L (2, 2, nreq 2) ]
    in
    Run.eq ~show:show_pending (T.pending t) [ (1, "GET /n?k=1"); (2, "POST /n?k=1"); (3, "GET /m?k=1"); (5, "GET /n?k=2") ];
    Run.eq ~show:show_list (List.filter (fun l -> String.starts_with ~prefix:"abort" l) (T.log t)) [ "abort #4 (superseded)" ];
    Run.eq ~show:show_list (List.map show_slot' (T.world t)) [ "Loading (1, None)"; "Loading (1, None)"; "Loading (2, None)" ]);
  Run.register "ui-runtime: respond twice" (fun () ->
    let t = T.start (rprog ()) in
    let t = T.send t (Load 2) in
    let t = T.respond t 1 (O.Done (T.response 200 "7")) in
    Run.eq ~show:show_slot' (T.world t).a (U.Ready (2, 7));
    let t = T.respond t 1 (O.Done (T.response 200 "8")) in
    has_line t "respond #1: not pending";
    let t = T.respond t 99 (O.Refused U.Offline) in
    has_line t "respond #99: not pending";
    Run.eq ~show:show_slot' (T.world t).a (U.Ready (2, 7));
    (* Refused and Unknown outcomes reach the slot through reply_of_outcome *)
    let t = T.send t (Load 3) in
    let t = T.respond t 2 (O.Unknown (U.Timeout 5)) in
    Run.eq ~show:show_slot' (T.world t).a (U.Failed (3, U.In_doubt (U.Timeout 5), Some 7)));
  Run.register "ui-runtime: offline at issue" (fun () ->
    (* nothing is sent while offline; the continuation receives Refused Offline *)
    let t = T.start (rprog ()) in
    let t = T.fire t "online" "false" in
    let t = T.send t (Load 1) in
    Run.eq ~show:show_pending (T.pending t) [];
    has_line t "fetch offline GET /n?k=1";
    Run.eq ~show:show_slot' (T.world t).a (U.Failed (1, U.Offline, None));
    let t = T.fire t "online" "true" in
    let t = T.send t (Load 1) in
    Run.eq ~show:show_pending (T.pending t) [ (1, "GET /n?k=1") ]);
  Run.register "ui-runtime: subs follow world" (fun () ->
    let subs w = if w.running then [ U.every 1000 (fun n -> Tick n) ] else [] in
    let t = T.start (rprog ~subs ()) in
    has_line t "sub+ every:1000";
    let t = T.tick t 2500 in
    Run.eq ~show:show_floats (T.world t).ticks [ 1794182401000.; 1794182402000. ];
    let t = T.send t Stop in
    has_line t "sub- every:1000";
    let t = T.tick t 5000 in
    Run.eq ~show:show_floats (T.world t).ticks [ 1794182401000.; 1794182402000. ];
    (* stop clears what is left *)
    let t = T.start (rprog ~subs:(fun _ -> [ U.every 10 (fun n -> Tick n); U.on_hash (fun s -> Got s) ]) ()) in
    T.stop t;
    let t = T.tick t 100 in
    let t = T.fire t "hash" "#x" in
    Run.eq (T.world t).ticks [];
    Run.eq (got t) []);
  Run.register "ui-runtime: newest callback" (fun () ->
    (* the callback closes over the world it was built from; the key every:1000 is kept across renders, and
       the table keeps the newest callback, so after two Incs a tick delivers Got "n=2", not "n=0" *)
    let subs w = [ U.every 1000 (fun _ -> Got ("n=" ^ string_of_int w.n)); U.on_hash (fun s -> Got (Printf.sprintf "hash %s n=%d" s w.n)) ] in
    let t = T.start (rprog ~subs ()) in
    let t = T.send t Inc in
    let t = T.send t Inc in
    let t = T.tick t 1000 in
    Run.eq ~show:show_list (got t) [ "n=2" ];
    let t = T.send t Inc in
    let t = T.fire t "hash" "#/b" in
    Run.eq ~show:show_list (got t) [ "n=2"; "hash #/b n=3" ];
    let t = T.tick t 1000 in
    Run.eq ~show:show_list (got t) [ "n=2"; "hash #/b n=3"; "n=3" ];
    (* kept, not restarted: one sub+ each, no sub- *)
    Run.eq (List.length (List.filter (( = ) "sub+ every:1000") (T.log t))) 1;
    no_line t "sub- every:1000");
  Run.register "ui-runtime: every 0 clamps" (fun () ->
    let t = T.start (rprog ~subs:(fun _ -> [ U.every 0 (fun n -> Tick n) ]) ()) in
    let t = T.tick t 3 in
    Run.eq ~show:show_floats (T.world t).ticks [ 1794182400001.; 1794182400002.; 1794182400003. ];
    let t = T.start (rprog ~init:[ U.delay (-5) Inc ] ()) in
    has_line t "delay 0";
    Run.eq (T.world t).n 0;
    let t = T.tick t 0 in
    Run.eq (T.world t).n 1);
  Run.register "ui-runtime: events" (fun () ->
    let subs _ =
      [ U.on_hash (fun s -> Got ("hash " ^ s));
        U.on_key (fun s -> Got ("key " ^ s));
        U.on_storage "token" (fun o -> Got ("token " ^ show_so o));
        U.on_visibility (fun b -> Got ("visible " ^ string_of_bool b));
        U.on_online (fun b -> Got ("online " ^ string_of_bool b)) ]
    in
    let t = T.start (rprog ~subs ()) in
    let t = T.fire t "hash" "#/a" in
    let t = T.fire t "storage-removed:token" "" in
    let t = T.fire t "storage:token" "v" in
    let t = T.fire t "storage:other" "w" in
    let t = T.fire t "key" "Escape" in
    let t = T.fire t "visibility" "false" in
    let t = T.fire t "online" "false" in
    Run.eq ~show:show_list (got t) [ "hash #/a"; "token None"; "token Some v"; "key Escape"; "visible false"; "online false" ]);
  Run.register "ui-runtime: click, input, submit" (fun () ->
    let view w =
      U.el "div" []
        [ U.text (string_of_int w.n);
          U.el "button" [ U.id "go"; U.on_click Inc ] [ U.text "go" ];
          U.el "button" [ U.id "off"; U.disabled true; U.on_click Inc ] [ U.text "off" ];
          U.el "input" [ U.id "q"; U.on_input (fun s -> Got ("q " ^ s)) ] [];
          U.el "form" [ U.id "f"; U.on_submit (fun f -> Got ("name " ^ show_so (U.field_opt f "name"))) ] [] ]
    in
    let t = T.start (rprog ~view ()) in
    let t = T.click t "go" in
    Run.eq (T.world t).n 1;
    let t = T.click t "nope" in
    has_line t "click #nope: no element";
    let t = T.click t "off" in
    has_line t "click #off: disabled";
    Run.eq (T.world t).n 1;
    let t = T.input t "q" "abc" in
    let t = T.submit t "f" [ ("name", "x") ] in
    Run.eq ~show:show_list (got t) [ "q abc"; "name Some x" ];
    Run.contains (T.html t) "<input id=\"q\" value=\"abc\">");
  (* 03 §4.11: a form without on-submit is prevented by the renderer, yet Ui.Test.submit still
     logs that nothing handled it, as click does on an element without on-click *)
  Run.register "ui-test: submit on a form without on-submit logs no handler" (fun () ->
    let view _ = U.el "div" [] [ U.el "form" [ U.id "f" ] []; U.el "button" [ U.id "b" ] [ U.text "b" ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.submit t "f" [ ("name", "x") ] in
    has_line t "submit #f: no handler";
    let t = T.click t "b" in
    has_line t "click #b: no handler";
    Run.eq (got t) []);
  (* press records the live node; release clicks it only if it is still the node at that id *)
  Run.register "ui-test: press then release clicks the same node" (fun () ->
    let view w = U.el "div" [] [ U.text (string_of_int w.n); U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "b" in
    Run.eq (T.world t).n 0;
    let t = T.release t "b" in
    Run.eq (T.world t).n 1;
    Run.eq ~show:show_list (List.filter (fun l -> String.starts_with ~prefix:"press" l || String.starts_with ~prefix:"release" l) (T.log t)) [];
    (* the press is consumed: a second release has nothing pressed *)
    let t = T.release t "b" in
    has_line t "release #b: nothing pressed";
    Run.eq (T.world t).n 1);
  Run.register "ui-test: release with no press" (fun () ->
    let view _ = U.el "div" [] [ U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.release t "b" in
    has_line t "release #b: nothing pressed";
    Run.eq (T.world t).n 0);
  Run.register "ui-test: release on a replaced node clicks the nearest ancestor handler" (fun () ->
    let view w =
      U.el "div" [ U.id "wrap"; U.on_click (Got "wrap") ]
        [ (if w.n = 0 then U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] else U.el "span" [ U.id "b" ] [ U.text "..." ]) ]
    in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    Run.contains (T.html t) {|<span id="b">...</span>|};
    let t = T.release t "b" in
    has_line t "release #b: pressed node replaced; click on div#wrap";
    Run.eq ~show:show_list (got t) [ "wrap" ];
    Run.eq (T.world t).n 1);
  Run.register "ui-test: release on a replaced node with no ancestor handler" (fun () ->
    let view w =
      U.el "div" [ U.id "wrap" ]
        [ (if w.n = 0 then U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] else U.el "span" [ U.id "b" ] [ U.text "..." ]) ]
    in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    let t = T.release t "b" in
    has_line t "release #b: pressed node replaced; no handler";
    Run.eq (got t) [];
    Run.eq (T.world t).n 1);
  (* the click goes to the nearest common ancestor; a wrapper the re-render made
     fresh (another tag, the same id and handler) was never the pressed node's ancestor *)
  Run.register "ui-test: release after the ancestor was replaced fires nothing" (fun () ->
    let view w =
      let b = U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] in
      if w.n = 0 then U.el "div" [ U.id "wrap"; U.on_click (Got "wrap") ] [ b ] else U.el "section" [ U.id "wrap"; U.on_click (Got "wrap") ] [ b ]
    in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    Run.contains (T.html t) {|<section id="wrap">|};
    let t = T.release t "b" in
    has_line t "release #b: pressed node replaced; no handler";
    Run.eq (got t) [];
    Run.eq (T.world t).n 1);
  Run.register "ui-test: press on a disabled or missing element logs as click does" (fun () ->
    let view _ = U.el "div" [] [ U.el "button" [ U.id "off"; U.disabled true; U.on_click Inc ] [ U.text "off" ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "off" in
    has_line t "press #off: disabled";
    let t = T.press t "nope" in
    has_line t "press #nope: no element";
    let t = T.release t "off" in
    has_line t "release #off: nothing pressed";
    Run.eq (T.world t).n 0);
  Run.register "ui-test: release after the pressed node is patched in place clicks it" (fun () ->
    let view w = U.el "div" [] [ U.el "button" [ U.id "b"; U.attr "title" (string_of_int w.n); U.on_click Inc ] [ U.text (string_of_int w.n) ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    Run.contains (T.html t) {|<button id="b" title="1">1</button>|};
    let t = T.release t "b" in
    Run.eq (T.world t).n 2;
    Run.eq ~show:show_list (List.filter (fun l -> String.starts_with ~prefix:"press" l || String.starts_with ~prefix:"release" l) (T.log t)) []);
  Run.register "ui-test: a second press replaces the first, a failed press clears it" (fun () ->
    let view _ =
      U.el "div" [ U.id "wrap"; U.on_click (Got "wrap") ]
        [ U.el "button" [ U.id "a"; U.on_click (Got "a") ] [ U.text "a" ]; U.el "button" [ U.id "b"; U.on_click (Got "b") ] [ U.text "b" ] ]
    in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "a" in
    let t = T.press t "b" in
    let t = T.release t "b" in
    Run.eq ~show:show_list (got t) [ "b" ];
    let t = T.press t "a" in
    let t = T.press t "b" in
    let t = T.release t "a" in
    has_line t "release #a: pressed node replaced; click on div#wrap";
    Run.eq ~show:show_list (got t) [ "b"; "wrap" ];
    let t = T.press t "a" in
    let t = T.press t "nope" in
    has_line t "press #nope: no element";
    let t = T.release t "a" in
    has_line t "release #a: nothing pressed";
    Run.eq ~show:show_list (got t) [ "b"; "wrap" ]);
  Run.register "ui-test: release on another id than the press with no ancestor handler" (fun () ->
    let view _ = U.el "div" [] [ U.el "button" [ U.id "a"; U.on_click (Got "a") ] [ U.text "a" ]; U.el "button" [ U.id "b"; U.on_click (Got "b") ] [ U.text "b" ] ] in
    let t = T.start (rprog ~view ()) in
    let t = T.press t "a" in
    let t = T.release t "b" in
    has_line t "release #b: pressed node replaced; no handler";
    Run.eq (got t) []);
  Run.register "ui-test: release when the node at the id is gone or disabled" (fun () ->
    let gone w = U.el "div" [] (if w.n = 0 then [ U.el "button" [ U.id "b"; U.on_click Inc ] [ U.text "go" ] ] else []) in
    let t = T.start (rprog ~view:gone ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    let t = T.release t "b" in
    has_line t "release #b: no element";
    Run.eq (T.world t).n 1;
    let off w = U.el "div" [] [ U.el "button" [ U.id "b"; U.disabled (w.n > 0); U.on_click Inc ] [ U.text "go" ] ] in
    let t = T.start (rprog ~view:off ()) in
    let t = T.press t "b" in
    let t = T.send t Inc in
    let t = T.release t "b" in
    has_line t "release #b: disabled";
    Run.eq (T.world t).n 1);
  Run.register "ui-runtime: reentrant dispatch" (fun () ->
    let t = T.start (rprog ()) in
    let t = T.send t Twice in
    Run.eq (got t) [];
    let t = T.tick t 0 in
    Run.eq ~show:show_list (got t) [ "first"; "second" ];
    (* a timer armed while timers fire waits for the next tick, even when due now *)
    let t = T.send t Chain in
    let t = T.tick t 0 in
    Run.eq ~show:show_list (got t) [ "first"; "second"; "chain" ];
    let t = T.tick t 0 in
    Run.eq ~show:show_list (got t) [ "first"; "second"; "chain"; "chained" ]);
  Run.register "ui-runtime: zero-delay chain terminates" (fun () ->
    (* update always returns delay 0: each tick advances exactly one hop *)
    let t = T.start (rprog ~init:[ U.delay 0 Loop ] ()) in
    Run.eq (T.world t).n 0;
    let t = T.tick t 0 in
    Run.eq (T.world t).n 1;
    let t = T.tick t 0 in
    let t = T.tick t 0 in
    let t = T.tick t 0 in
    Run.eq (T.world t).n 4;
    (* an interval armed before the tick still fires once per period: 1 ms over 10 ms is 10 times *)
    let t = T.start (rprog ~subs:(fun _ -> [ U.every 1 (fun n -> Tick n) ]) ()) in
    let t = T.tick t 10 in
    Run.eq (List.length (T.world t).ticks) 10);
  Run.register "ui-runtime: log effects" (fun () ->
    let init = [ U.storage_set "token" "s3cret"; U.batch [ U.storage_remove "old"; U.replace_url "/a" ]; U.navigate "/b"; U.focus "q"; U.log "hello" ] in
    let t = T.start (rprog ~init ()) in
    List.iter (has_line t) [ "storage-set token"; "storage-remove old"; "replace-url /a"; "navigate /b"; "focus q"; "log hello" ];
    if List.exists (fun l -> let n = String.length "s3cret" in let rec go i = i + n <= String.length l && (String.sub l i n = "s3cret" || go (i + 1)) in go 0) (T.log t) then
      failwith "a log line carries the stored value";
    (* in effect order *)
    let idx l = let rec go i = function [] -> -1 | x :: r -> if x = l then i else go (i + 1) r in go 0 (T.log t) in
    if not (idx "storage-set token" < idx "storage-remove old" && idx "replace-url /a" < idx "navigate /b" && idx "focus q" < idx "log hello") then
      failwith (show_list (T.log t)));
  (* a key present several times fires every callback in list order *)
  Run.register "ui-runtime: duplicate sub keys" (fun () ->
    let subs _ =
      [ U.every 1000 (fun _ -> Got "clock"); U.on_hash (fun s -> Got ("h1 " ^ s)) ]
      @ [ U.every 1000 (fun _ -> Got "poll"); U.on_hash (fun s -> Got ("h2 " ^ s)) ]
    in
    let t = T.start (rprog ~subs ()) in
    let t = T.tick t 3000 in
    let t = T.fire t "hash" "#a" in
    let count x = List.length (List.filter (( = ) x) (got t)) in
    (* the world is "3 3 1 1": both tickers three times, both listeners once *)
    Run.eq ~show:show_list (List.map (fun x -> x ^ "=" ^ string_of_int (count x)) [ "clock"; "poll"; "h1 #a"; "h2 #a" ])
      [ "clock=3"; "poll=3"; "h1 #a=1"; "h2 #a=1" ];
    Run.eq ~show:show_list (List.filteri (fun i _ -> i < 2) (got t)) [ "clock"; "poll" ];
    Run.eq ~show:show_list (List.filter (fun x -> String.length x > 1 && x.[0] = 'h') (got t)) [ "h1 #a"; "h2 #a" ];
    (* still one timer and one listener per key *)
    Run.eq (List.length (List.filter (( = ) "sub+ every:1000") (T.log t))) 1;
    Run.eq (List.length (List.filter (( = ) "sub+ hash") (T.log t))) 1;
    (* the list per key is replaced each step: dropping one of the two keeps the key running *)
    let subs w = if w.running then [ U.every 1000 (fun _ -> Got "a"); U.every 1000 (fun _ -> Got "b") ] else [ U.every 1000 (fun _ -> Got "b") ] in
    let t = T.start (rprog ~subs ()) in
    let t = T.tick t 1000 in
    let t = T.send t Stop in
    let t = T.tick t 1000 in
    Run.eq ~show:show_list (got t) [ "a"; "b"; "b" ];
    no_line t "sub- every:1000");
  (* a raise in update, view or subs leaves the world and the DOM as before the step *)
  Run.register "ui-runtime: raising step" (fun () ->
    let view w = if List.mem "chain" w.got then failwith "boom" else rview w in
    let t = T.start (rprog ~view ()) in
    let t = T.send t Inc in
    (match T.send t (Got "chain") with _ -> failwith "no raise" | exception Failure m when m = "boom" -> ());
    Run.eq ~show:show_list (got t) [];
    Run.eq ~show:Fun.id (T.html t) "<div>1</div>";
    no_line t "delay 0";
    let t = T.send t Inc in
    Run.eq (T.world t).n 2;
    Run.eq ~show:Fun.id (T.html t) "<div>2</div>";
    let subs w = if w.n = 3 then failwith "subs" else [ U.every 1000 (fun _ -> Got "tick") ] in
    let t = T.start (rprog ~subs ()) in
    let t = T.send (T.send t Inc) Inc in
    (match T.send t Inc with _ -> failwith "no raise" | exception Failure m when m = "subs" -> ());
    Run.eq (T.world t).n 2;
    Run.eq ~show:Fun.id (T.html t) "<div>2</div>";
    let t = T.tick t 1000 in
    Run.eq ~show:show_list (got t) [ "tick" ])

let init () =
  Run.register "ui-rt: slot load" (fun () ->
    let s, fx = U.load U.Idle 1 r on in
    Run.eq ~show:show_slot s (U.Loading (1, None));
    Run.eq ~show:show_fetch (fetch_of fx) (Some (1, None, true));
    let s, fx = U.load (U.Loading (1, Some "x")) 1 r on in
    Run.eq ~show:show_slot s (U.Loading (1, Some "x"));
    Run.eq (match fx with U.Fx_none -> true | _ -> false) true;
    let s, fx = U.load (U.Loading (1, Some "x")) 2 r on in
    Run.eq ~show:show_slot s (U.Loading (2, Some "x"));
    Run.eq ~show:show_fetch (fetch_of fx) (Some (2, Some 1, true));
    let s, fx = U.load (U.Ready (1, "x")) 1 r on in
    Run.eq ~show:show_slot s (U.Loading (1, Some "x"));
    Run.eq ~show:show_fetch (fetch_of fx) (Some (1, None, true));
    (* the continuation receives the key and the reply as an outcome *)
    match fx with
    | U.Fx_fetch f -> (
        Run.eq f.req.U.url "/x";
        match f.on (U.Reply_unknown (U.Lost "x")) with O.Unknown (U.Lost "x") -> () | _ -> failwith "on")
    | _ -> failwith "no fetch");
  (* keys compare with Stdlib.compare, so a nan key is equal to itself (as in the runtime) *)
  Run.register "ui-rt: nan key" (fun () ->
    let s, fx = U.load (U.Loading (Float.nan, None)) Float.nan r on in
    Run.eq (match (s, fx) with U.Loading (k, None), U.Fx_none -> Float.is_nan k | _ -> false) true;
    match U.settle (U.Loading (Float.nan, None)) Float.nan (O.Done (resp "7")) (fun r -> Ok (U.body_of r)) with
    | U.Ready (_, "7") -> ()
    | _ -> failwith "settle dropped a nan key");
  Run.register "ui-rt: load from Failed retries" (fun () ->
    let s, fx = U.load (U.Failed (1, U.Offline, Some "x")) 1 r on in
    Run.eq ~show:show_slot s (U.Loading (1, Some "x"));
    Run.eq ~show:show_fetch (fetch_of fx) (Some (1, None, true)));
  Run.register "ui-rt: settle" (fun () ->
    let ok (rs : U.response) = Ok (U.body_of rs) in
    Run.eq ~show:show_slot (U.settle (U.Loading (1, None)) 1 (O.Done (resp "v")) ok) (U.Ready (1, "v"));
    Run.eq ~show:show_slot (U.settle (U.Loading (1, None)) 1 (O.Done (resp "v")) (fun _ -> Error "m")) (U.Failed (1, U.Decode "m", None));
    Run.eq ~show:show_slot (U.settle (U.Loading (1, None)) 1 (O.Refused U.Offline) ok) (U.Failed (1, U.Offline, None));
    Run.eq ~show:show_slot (U.settle (U.Loading (1, None)) 1 (O.Unknown (U.Lost "reset")) ok) (U.Failed (1, U.In_doubt (U.Lost "reset"), None));
    (* Refused stays plain (not sent, safe to retry); Unknown is In_doubt *)
    Run.eq ~show:show_slot (U.settle (U.Loading (1, Some "p")) 1 (O.Refused (U.Network "x")) ok) (U.Failed (1, U.Network "x", Some "p"));
    Run.eq ~show:show_slot (U.settle (U.Loading (1, Some "p")) 1 (O.Unknown (U.Timeout 30)) ok) (U.Failed (1, U.In_doubt (U.Timeout 30), Some "p"));
    Run.eq ~show:show_slot (U.settle (U.Loading (1, Some "p")) 2 (O.Done (resp "v")) ok) (U.Loading (1, Some "p"));
    List.iter
      (fun s -> Run.eq ~show:show_slot (U.settle s 1 (O.Done (resp "v")) ok) s)
      [ U.Idle; U.Ready (1, "r"); U.Failed (1, U.Offline, Some "p") ]);
  Run.register "ui-rt: settle on status 500" (fun () ->
    let rs = resp ~status:500 "boom" in
    Run.eq ~show:show_slot (U.settle (U.Loading (1, Some "old")) 1 (O.Done rs) (fun _ -> Ok "v")) (U.Ready (1, "v"));
    let checked (r : U.response) = if r.status < 200 || r.status > 299 then Error ("status " ^ string_of_int r.status) else Ok r.body in
    Run.eq ~show:show_slot (U.settle (U.Loading (1, Some "old")) 1 (O.Done rs) checked) (U.Failed (1, U.Decode "status 500", Some "old")));
  Run.register "ui-rt: ready and loading" (fun () ->
    Run.eq ~show:show_so (U.ready_opt U.Idle) None;
    Run.eq ~show:show_so (U.ready_opt (U.Loading (1, Some "p"))) (Some "p");
    Run.eq ~show:show_so (U.ready_opt (U.Loading (1, None))) None;
    Run.eq ~show:show_so (U.ready_opt (U.Ready (1, "r"))) (Some "r");
    Run.eq ~show:show_so (U.ready_opt (U.Failed (1, U.Offline, Some "p"))) (Some "p");
    Run.eq (List.map U.is_loading [ U.Idle; U.Loading (1, None); U.Ready (1, "r"); U.Failed (1, U.Offline, None) ]) [ false; true; false; false ];
    Run.eq ~show:show_slot (U.reset (U.Ready (1, "r"))) U.Idle);
  Run.register "ui-rt: classify" (fun () ->
    let post = r |> U.with_method U.Post and patch = r |> U.with_method U.Patch in
    let c req ~online res = show_reply (U.classify req ~online res) in
    Run.eq ~show:Fun.id (c post ~online:false (Ok (resp "x"))) "Reply_refused Offline";
    Run.eq ~show:Fun.id (c r ~online:false (Error (U.Rejected "TypeError"))) "Reply_refused Offline";
    Run.eq ~show:Fun.id (c r ~online:true (Error (U.Rejected "TypeError"))) "Reply_refused Network TypeError";
    Run.eq ~show:Fun.id (c (U.with_method U.Head r) ~online:true (Error (U.Rejected "TypeError"))) "Reply_refused Network TypeError";
    Run.eq ~show:Fun.id (c post ~online:true (Error (U.Rejected "TypeError"))) "Reply_unknown Network TypeError";
    Run.eq ~show:Fun.id (c r ~online:true (Error U.Timed_out)) "Reply_refused Timeout 30000";
    Run.eq ~show:Fun.id (c patch ~online:true (Error U.Timed_out)) "Reply_unknown Timeout 30000";
    Run.eq ~show:Fun.id (c (U.with_timeout_ms 5 patch) ~online:true (Error U.Timed_out)) "Reply_unknown Timeout 5";
    Run.eq ~show:Fun.id (c r ~online:true (Error (U.Body_lost "x"))) "Reply_unknown Lost x";
    Run.eq ~show:Fun.id (c post ~online:true (Error (U.Body_lost "x"))) "Reply_unknown Lost x";
    Run.eq ~show:Fun.id (c post ~online:true (Ok (resp ~status:503 ""))) "Reply 503";
    Run.eq ~show:Fun.id (c r ~online:true (Ok (resp ~status:200 ""))) "Reply 200";
    (* reply and outcome are inverse *)
    List.iter
      (fun rp -> Run.eq ~show:show_reply (U.reply_of_outcome (U.outcome_of_reply rp)) rp)
      [ U.Reply (resp "a"); U.Reply_refused U.Offline; U.Reply_unknown (U.Timeout 3) ];
    (match U.outcome_of_reply (U.Reply_refused (U.Network "n")) with O.Refused (U.Network "n") -> () | _ -> failwith "refused"));
  Run.register "ui-rt: request and response" (fun () ->
    Run.eq (U.request "/a") { U.meth = U.Get; url = "/a"; headers = []; body = None; timeout_ms = 30000 };
    let q = U.request "/a" |> U.with_method U.Put |> U.with_header "A" "1" |> U.with_header "B" "2" |> U.with_body "b" |> U.with_timeout_ms 7 in
    Run.eq q { U.meth = U.Put; url = "/a"; headers = [ ("A", "1"); ("B", "2") ]; body = Some "b"; timeout_ms = 7 };
    Run.eq ~show:show_list (List.map U.meth_name [ U.Get; U.Head; U.Post; U.Put; U.Patch; U.Delete ]) [ "GET"; "HEAD"; "POST"; "PUT"; "PATCH"; "DELETE" ];
    let rs = U.make_response 201 [ ("X-A", "1"); ("x-a", "2") ] "body" in
    Run.eq (U.status_of rs) 201;
    Run.eq ~show:Fun.id (U.body_of rs) "body";
    Run.eq (U.headers_of rs) [ ("X-A", "1"); ("x-a", "2") ];
    Run.eq ~show:show_so (U.header_opt rs "x-A") (Some "1");
    Run.eq ~show:show_so (U.header_opt rs "y") None;
    Run.eq ~show:show_so (U.field_opt [ ("a", "1"); ("a", "2") ] "a") (Some "1");
    Run.eq ~show:show_so (U.field_opt [] "a") None);
  Run.register "ui-rt: sub keys and diff" (fun () ->
    let f _ = 0 and f2 _ = 2 and h _ = 3 in
    Run.eq ~show:Fun.id (U.sub_key (U.Every (60000, f))) "every:60000";
    Run.eq ~show:Fun.id (U.sub_key (U.On_storage ("token", fun _ -> 0))) "storage:token";
    Run.eq ~show:show_list
      (List.map U.sub_key [ U.on_hash h; U.on_key h; U.on_visibility (fun _ -> 0); U.on_online (fun _ -> 0); U.every 5 f; U.on_storage "k" (fun _ -> 0) ])
      [ "hash"; "key"; "visibility"; "online"; "every:5"; "storage:k" ];
    let started, stopped, kept = U.sub_diff [ ("every:1000", U.Every (1000, f)) ] [ U.Every (1000, f2); U.On_hash h ] in
    Run.eq ~show:show_list (List.map fst started) [ "hash" ];
    Run.eq ~show:show_list stopped [];
    Run.eq ~show:show_list (List.map fst kept) [ "every:1000" ];
    (match kept with [ (_, U.Every (_, g)) ] -> Run.eq (g 0.) 2 | _ -> failwith "kept");
    let started, _, _ = U.sub_diff [] [ U.On_key (fun _ -> 1); U.On_hash h; U.On_key (fun _ -> 9) ] in
    Run.eq ~show:show_list (List.map fst started) [ "key"; "hash" ];
    (match started with (_, U.On_key g) :: _ -> Run.eq (g "x") 9 | _ -> failwith "last callback");
    let started, stopped, kept = U.sub_diff [ ("hash", U.On_hash h) ] [] in
    Run.eq (started, kept) ([], []);
    Run.eq ~show:show_list stopped [ "hash" ]);
  Run.register "ui-rt: to_html" (fun () ->
    Run.eq ~show:Fun.id (U.to_html (U.el "p" [ U.class_ "s"; U.attr "title" "a\"b" ] [ U.text "<x> & 'y'" ])) "<p class=\"s\" title=\"a&quot;b\">&lt;x&gt; &amp; &#39;y&#39;</p>";
    Run.eq ~show:Fun.id (U.to_html (U.el "div" [] [ U.html "<b>ok</b>" ])) "<div><span><b>ok</b></span></div>";
    Run.eq ~show:Fun.id (U.to_html (U.el "input" [ U.value "v"; U.checked true; U.disabled false; U.on_click 1 ] [])) "<input value=\"v\" checked>";
    Run.eq ~show:Fun.id (U.to_html (U.keyed "k" (U.text "t"))) "t";
    Run.eq ~show:Fun.id
      (U.to_html
         (U.el "ul" [ U.id "l"; U.data "k" "1"; U.disabled true; U.checked false ]
            [ U.keyed "a" (U.el "li" [ U.href "/h"; U.src "/s"; U.on_input Fun.id ] [ U.text "a" ]); U.el "br" [] []; U.el "li" [] [] ]))
      "<ul id=\"l\" data-k=\"1\" disabled><li href=\"/h\" src=\"/s\">a</li><br><li></li></ul>";
    Run.eq ~show:Fun.id (U.escape_html "&<>\"'x") "&amp;&lt;&gt;&quot;&#39;x";
    Run.eq ~show:show_list (List.filter U.void_element [ "area"; "br"; "col"; "hr"; "img"; "input"; "source"; "track"; "wbr"; "div"; "p" ])
      [ "area"; "br"; "col"; "hr"; "img"; "input"; "source"; "track"; "wbr" ]);
  Run.register "ui-rt: to_html deep" (fun () ->
    let rec nest n acc = if n = 0 then acc else nest (n - 1) (U.el "div" [] [ acc ]) in
    let deep = nest 99_999 (U.el "div" [] []) in
    Run.eq (String.length (U.to_html deep)) (100_000 * 11);
    let flat = U.el "div" [] (List.init 100_000 (fun _ -> U.el "div" [] [])) in
    Run.eq (String.length (U.to_html flat)) (100_001 * 11));
  Run.register "ui-rt: now" (fun () ->
    Run.eq ~show:Fun.id (U.now_to_string 1794182400000.) "2026-11-09T00:00:00.000Z";
    Run.eq ~show:Fun.id (U.now_to_string 0.) "1970-01-01T00:00:00.000Z";
    Run.eq ~show:Fun.id (U.now_to_string 951782399999.) "2000-02-28T23:59:59.999Z";
    Run.eq ~show:Fun.id (U.now_to_string 951868800123.) "2000-03-01T00:00:00.123Z";
    Run.eq ~show:Fun.id (U.now_to_string (-1.)) "1969-12-31T23:59:59.999Z";
    Run.eq (U.elapsed_ms 1500. 500.) 1000;
    Run.eq (U.elapsed_ms 500. 1500.) 0;
    Run.eq (U.elapsed_ms 1e13 0.) 2147483647;
    Run.eq (U.elapsed_ms Float.nan 0.) 0);
  Run.register "ui-rt: map_fx" (fun () ->
    Run.eq (U.map_fx succ (U.Fx_batch [ U.Fx_delay (5, 1); U.Fx_none ])) (U.Fx_batch [ U.Fx_delay (5, 2); U.Fx_none ]);
    Run.eq (U.map_fx succ (U.batch [ U.none; U.delay 1 1; U.storage_set "k" "v"; U.storage_remove "k"; U.replace_url "/u"; U.navigate "/n"; U.focus "i"; U.log "l" ]))
      (U.Fx_batch [ U.Fx_none; U.Fx_delay (1, 2); U.Fx_storage_set ("k", "v"); U.Fx_storage_remove "k"; U.Fx_replace_url "/u"; U.Fx_navigate "/n"; U.Fx_focus "i"; U.Fx_log "l" ]);
    let fx = U.fetch 7 r (fun k o -> match o with O.Done _ -> k | _ -> -k) in
    (match fx with
     | U.Fx_fetch f -> Run.eq (f.supersedes = None, f.from_load) (true, false)
     | _ -> failwith "fetch");
    match U.map_fx succ fx with
    | U.Fx_fetch f ->
        Run.eq (f.on (U.Reply (resp "x"))) 8;
        Run.eq (f.on (U.Reply_refused U.Offline)) (-6)
    | _ -> failwith "mapped fetch");
  Run.register "ui-rt: program and step" (fun () ->
    let p =
      U.make ~init:(fun () -> (0, [ U.none ])) ~update:(fun w a -> (w + a, [ U.log (string_of_int a) ]))
        ~view:(fun w -> U.text (string_of_int w)) ~subs:(fun w -> if w > 0 then [ U.every 1000 (fun _ -> 1) ] else [])
    in
    let w, _ = p.init () in
    let w, fx = U.step p w 5 in
    Run.eq w 5;
    Run.eq fx [ U.Fx_log "5" ];
    Run.eq ~show:Fun.id (U.to_html (p.view w)) "5";
    Run.eq (List.map U.sub_key (p.subs w)) [ "every:1000" ]);
  render_tests ();
  runtime_tests ();
  select_tests ()

(* ui.nli sentences that need the runtime, each test named by the sentence it pins *)
let init_group () =
  Run.register "ui-rt: instant floors the browser's milliseconds to microseconds; a NaN or infinite now is the epoch" (fun () ->
    let us t = Nl_rt.Wide.to_int (U.instant t) in
    Run.eq ~show:string_of_int (us 1.5) 1500;
    Run.eq ~show:string_of_int (us 0.0015) 1;
    Run.eq ~show:string_of_int (us (-0.0005)) (-1);
    Run.eq ~show:string_of_int (us 1794182400000.) 1794182400000000;
    List.iter (fun t -> Run.eq ~show:string_of_int (us t) 0) [ Float.nan; Float.infinity; Float.neg_infinity ]);
  Run.register "ui-rt: Test.request-text is the pending request in full, None when no request of that id is pending" (fun () ->
    let req = U.with_body "{\"a\":1}" (U.with_header "X-Key" "k1" (U.with_header "Content-Type" "application/json" (U.with_method U.Post (U.request "/x?q=1")))) in
    let prog = U.make ~init:(fun () -> ((), [ U.fetch 1 req (fun _ _ -> ()); U.fetch 2 (U.request "/y") (fun _ _ -> ()) ])) ~update:(fun w () -> (w, [])) ~view:(fun () -> U.text "") ~subs:(fun () -> []) in
    let t = T.start prog in
    Run.eq ~show:(function Some s -> s | None -> "None") (T.request_text t 1) (Some "POST /x?q=1\nContent-Type: application/json\nX-Key: k1\n\n{\"a\":1}");
    Run.eq ~show:(function Some s -> s | None -> "None") (T.request_text t 2) (Some "GET /y");
    Run.eq (T.request_text t 3) None;
    let t = T.respond t 2 (O.Done (T.response 200 "")) in
    Run.eq (T.request_text t 2) None;
    T.stop t)
