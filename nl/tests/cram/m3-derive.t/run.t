Without --derive, derived forms are stubs (08 §4.2)
  $ nl expand --format text show.nl
  (type point
    (record (x : int) (y : int))
    (derive show))
  
  (derived point show)
  
  (type shape
    (| (Circle float) (Rect float float) Empty)
    (derive show))
  
  (derived shape show)
  
  (val origin : string
    (show-point {x 0 y 0}))

With --derive, the generated forms with their hygiene marks
  $ nl expand --format text --derive show.nl
  (type point
    (record (x : int) (y : int))
    (derive show))
  
  (fn pp-point ((fmt#1 : Format.formatter) (v#1 : point)) : unit
    (Format.pp-record fmt#1
      [(tuple "x" (lambda ((f#1 : Format.formatter)) (Format.pp-int f#1 (. v#1 x))))
       (tuple "y" (lambda ((f#1 : Format.formatter)) (Format.pp-int f#1 (. v#1 y))))]))
  
  (fn show-point ((v#2 : point)) : string
    (Format.to-string pp-point v#2))
  
  (type shape
    (| (Circle float) (Rect float float) Empty)
    (derive show))
  
  (fn pp-shape ((fmt#3 : Format.formatter) (v#3 : shape)) : unit
    (match v#3
      ((Circle x0#3)
       (Format.pp-ctor fmt#3
         "Circle"
         [(lambda ((f#3 : Format.formatter)) (Format.pp-float f#3 x0#3))]))
      ((Rect x0#3 x1#3)
       (Format.pp-ctor fmt#3
         "Rect"
         [(lambda ((f#3 : Format.formatter)) (Format.pp-float f#3 x0#3))
          (lambda ((f#3 : Format.formatter)) (Format.pp-float f#3 x1#3))]))
      (Empty (Format.pp-ctor fmt#3 "Empty" []))))
  
  (fn show-shape ((v#4 : shape)) : string
    (Format.to-string pp-shape v#4))
  
  (val origin : string
    (show-point {x 0 y 0}))

JSON lists the derived items in both modes
  $ nl expand --format json show.nl
  {"path":[],"input":"(type point\n  (record (x : int) (y : int))\n  (derive show))\n\n(type shape\n  (| (Circle float) (Rect float float) Empty)\n  (derive show))\n\n(val origin : string\n  (show-point {x 0 y 0}))\n","output":"(type point\n  (record (x : int) (y : int))\n  (derive show))\n\n(derived point show)\n\n(type shape\n  (| (Circle float) (Rect float float) Empty)\n  (derive show))\n\n(derived shape show)\n\n(val origin : string\n  (show-point {x 0 y 0}))\n","steps":[{"macro":"derive/show","path":[0,3],"clause":0,"depth":0},{"macro":"derive/show","path":[0,3],"clause":0,"depth":0},{"macro":"derive/show","path":[1,3],"clause":0,"depth":0},{"macro":"derive/show","path":[1,3],"clause":0,"depth":0}],"derived":[{"type":"point","deriver":"show"},{"type":"shape","deriver":"show"}]}
  $ nl expand --derive --format json show.nl | head -c 300
  {"path":[],"input":"(type point\n  (record (x : int) (y : int))\n  (derive show))\n\n(type shape\n  (| (Circle float) (Rect float float) Empty)\n  (derive show))\n\n(val origin : string\n  (show-point {x 0 y 0}))\n","output":"(type point\n  (record (x : int) (y : int))\n  (derive show))\n\n(fn pp-po

Emitted OCaml
  $ nl emit --format text show.nl
  type point = { x : int; y : int }
  
  let pp_point (fmt__1 : Format.formatter) (v__1 : point) : unit =
    Nl_rt.Pp.record fmt__1
      [
        ("x", fun f__1 -> Nl_rt.Pp.int f__1 v__1.x);
        ("y", fun f__1 -> Nl_rt.Pp.int f__1 v__1.y);
      ]
  
  let show_point (v__2 : point) : string = Nl_rt.Pp.to_string pp_point v__2
  
  type shape = Circle of float | Rect of float * float | Empty
  
  let pp_shape (fmt__3 : Format.formatter) (v__3 : shape) : unit =
    match v__3 with
    | Circle x0__3 ->
        Nl_rt.Pp.ctor fmt__3 "Circle" [ (fun f__3 -> Nl_rt.Pp.float f__3 x0__3) ]
    | Rect (x0__3, x1__3) ->
        Nl_rt.Pp.ctor fmt__3 "Rect"
          [
            (fun f__3 -> Nl_rt.Pp.float f__3 x0__3);
            (fun f__3 -> Nl_rt.Pp.float f__3 x1__3);
          ]
    | Empty -> Nl_rt.Pp.ctor fmt__3 "Empty" []
  
  let show_shape (v__4 : shape) : string = Nl_rt.Pp.to_string pp_shape v__4
  let origin : string = show_point { x = 0; y = 0 }
  $ nl emit --format text show-param.nl
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  
  let rec pp_tree : type a.
      (Format.formatter -> a -> unit) -> Format.formatter -> a tree -> unit =
   fun (pp_a__1 : Format.formatter -> a -> unit) (fmt__1 : Format.formatter)
       (v__1 : a tree) ->
    match v__1 with
    | Leaf -> Nl_rt.Pp.ctor fmt__1 "Leaf" []
    | Node (x0__1, x1__1, x2__1) ->
        Nl_rt.Pp.ctor fmt__1 "Node"
          [
            (fun f__1 -> pp_tree pp_a__1 f__1 x0__1);
            (fun f__1 -> pp_a__1 f__1 x1__1);
            (fun f__1 -> pp_tree pp_a__1 f__1 x2__1);
          ]
  
  let show_tree (pp_a__2 : Format.formatter -> 'a -> unit) (v__2 : 'a tree) :
      string =
    Nl_rt.Pp.to_string (pp_tree pp_a__2) v__2
  
  let t : string = show_tree Nl_rt.Pp.int (Node (Leaf, 1, Leaf))
  $ nl emit --format text show-rec.nl
  type expr = Num of int | Add of expr * expr | Let of binding * expr
  and binding = { name : string; value : expr }
  
  let rec pp_expr (fmt__1 : Format.formatter) (v__1 : expr) : unit =
    match v__1 with
    | Num x0__1 ->
        Nl_rt.Pp.ctor fmt__1 "Num" [ (fun f__1 -> Nl_rt.Pp.int f__1 x0__1) ]
    | Add (x0__1, x1__1) ->
        Nl_rt.Pp.ctor fmt__1 "Add"
          [ (fun f__1 -> pp_expr f__1 x0__1); (fun f__1 -> pp_expr f__1 x1__1) ]
    | Let (x0__1, x1__1) ->
        Nl_rt.Pp.ctor fmt__1 "Let"
          [
            (fun f__1 -> pp_binding f__1 x0__1); (fun f__1 -> pp_expr f__1 x1__1);
          ]
  
  and pp_binding (fmt__3 : Format.formatter) (v__3 : binding) : unit =
    Nl_rt.Pp.record fmt__3
      [
        ("name", fun f__3 -> Nl_rt.Pp.string f__3 v__3.name);
        ("value", fun f__3 -> pp_expr f__3 v__3.value);
      ]
  
  let show_expr (v__2 : expr) : string = Nl_rt.Pp.to_string pp_expr v__2
  let show_binding (v__4 : binding) : string = Nl_rt.Pp.to_string pp_binding v__4
  
  type ids = int list
  
  let pp_ids (fmt__5 : Format.formatter) (v__5 : int list) : unit =
    Nl_rt.Pp.list Nl_rt.Pp.int fmt__5 v__5
  
  let show_ids (v__6 : int list) : string = Nl_rt.Pp.to_string pp_ids v__6
  
  type pair = { p : int * string; o : char option }
  
  let pp_pair (fmt__7 : Format.formatter) (v__7 : pair) : unit =
    Nl_rt.Pp.record fmt__7
      [
        ( "p",
          fun f__7 ->
            (fun f__7 p__7 ->
              let y0__7, y1__7 = p__7 in
              Nl_rt.Pp.tuple f__7
                [
                  (fun g__7 -> Nl_rt.Pp.int g__7 y0__7);
                  (fun g__7 -> Nl_rt.Pp.string g__7 y1__7);
                ])
              f__7 v__7.p );
        ("o", fun f__7 -> Nl_rt.Pp.option Nl_rt.Pp.char f__7 v__7.o);
      ]
  
  let show_pair (v__8 : pair) : string = Nl_rt.Pp.to_string pp_pair v__8

Deriver errors (08 §10)
  $ nl check --format json --deterministic errors-unknown.nl
  {"schema":1,"code":"expand/derive-unknown","severity":"error","message":"unknown deriver `shwo`","explanation":"Derivers are compiler built-ins with fixed names (show eq compare hash yojson sexp gen of-req-json to-req-json route-params sql-params sql-row sql-conflict); any other name in a derive clause generates nothing.","span":{"file":"errors-unknown.nl","start":39,"end":43,"line":1,"col":40,"end_line":1,"end_col":44,"path":[0,3,1]},"fixes":[{"title":"use show","applicability":"maybe","class":"local","edits":[{"file":"errors-unknown.nl","path":[0,3,1],"replace":"show"}]}],"related":{"doc":"nl-docs#expand/derive-unknown","see":[]},"root_cause_id":"d257e5"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic errors-gadt.nl
  {"schema":1,"code":"expand/derive-gadt","severity":"error","message":"cannot derive `show` for GADT `expr`: use a hand-written function","explanation":"Derived code needs one uniform recursion shape, which GADTs and existential types do not have; write the function by hand.","span":{"file":"errors-gadt.nl","start":0,"end":102,"line":1,"col":1,"end_line":1,"end_col":103,"path":[0]},"fixes":[{"title":"hand-write the function","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#expand/derive-gadt","see":[]},"root_cause_id":"cf99d1"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic errors-function.nl
  {"schema":1,"code":"expand/derive-function-field","severity":"error","message":"cannot derive `show` for the function-typed field `run`; mark it (opaque)","explanation":"Functions cannot be printed, compared, hashed or serialised, so a function-typed field must be marked (opaque) to be skipped.","span":{"file":"errors-function.nl","start":38,"end":58,"line":1,"col":39,"end_line":1,"end_col":59,"path":[0,2,2]},"fixes":[{"title":"mark the field (opaque)","applicability":"maybe","class":"local","edits":[{"file":"errors-function.nl","path":[0,2,2,2],"insert_after":"(opaque)"}]}],"related":{"doc":"nl-docs#expand/derive-function-field","see":[]},"root_cause_id":"68a4fb"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic errors-attr.nl
  {"schema":1,"code":"expand/derive-attr","severity":"error","message":"unrecognised field attribute (keyy \"ex\"); derivers accept (key \"name\"), (default expr) and (opaque)","explanation":"Derivers understand only the field attributes (key \"name\"), (default expr) and (opaque); anything else would be silently ignored.","span":{"file":"errors-attr.nl","start":29,"end":40,"line":1,"col":30,"end_line":1,"end_col":41,"path":[0,2,1,3]},"fixes":[{"title":"remove it, or use (key \"name\"), (default expr) or (opaque)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#expand/derive-attr","see":[]},"root_cause_id":"abf3df"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic errors-unsupported.nl
  {"schema":1,"code":"expand/derive-unsupported","severity":"error","message":"`show` cannot derive for field n : (ref int); mark it (opaque)","explanation":"A deriver cannot see through references, atomics, mutexes, sendable wrappers, refinements or opaque prelude types; mark such a field (opaque) or write the function by hand.","span":{"file":"errors-unsupported.nl","start":22,"end":37,"line":1,"col":23,"end_line":1,"end_col":38,"path":[0,2,1]},"fixes":[{"title":"mark the field (opaque)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#expand/derive-unsupported","see":[]},"root_cause_id":"eacd27"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A type error inside derived code is reported in expanded coordinates with the deriver as origin
  $ nl check --format json --deterministic --terse errors-undeclared.nl
  {"schema":1,"code":"type/unknown","severity":"error","message":"unknown type widget","span":{"file":"errors-undeclared.nl","start":0,"end":47,"line":1,"col":1,"end_line":1,"end_col":48,"path":[0]},"fixes":[{"title":"declare type widget, or use a single-letter type variable","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/unknown","see":[]},"root_cause_id":"49629a"}
  {"schema":1,"code":"type/unbound","severity":"error","message":"unbound name pp-widget","span":{"file":"errors-undeclared.nl","start":41,"end":45,"line":1,"col":42,"end_line":1,"end_col":46,"path":[0,3,2,5,2,0,2,2,0],"stage":"expanded","origin":{"macro":"derive/show","call_path":[0,3]}},"env":[{"name":"f","type":"Format.formatter"},{"name":"v","type":"wrap"},{"name":"fmt","type":"Format.formatter"}],"fixes":[{"title":"define pp-widget or open the module that provides it","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/unbound","see":[]},"root_cause_id":"4ffc7b"}
  {"summary":{"errors":2,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Sig items after a deriving item keep their source paths ("declared in signature here")
  $ nl check --format json --deterministic --terse errors-sig.nl
  {"schema":1,"code":"type/missing-item","severity":"error","message":"the module lacks val pp-t, which its signature requires","span":{"file":"errors-sig.nl","start":0,"end":64,"line":1,"col":1,"end_line":1,"end_col":65,"path":[0]},"secondary":[{"span":{"file":"errors-sig.nl","start":15,"end":37,"line":1,"col":16,"end_line":1,"end_col":38,"path":[0,2,1]},"label":"declared in signature here"}],"fixes":[{"title":"define val pp-t in the module","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/missing-item","see":[]},"root_cause_id":"358be6"}
  {"schema":1,"code":"type/missing-item","severity":"error","message":"the module lacks val show-t, which its signature requires","span":{"file":"errors-sig.nl","start":0,"end":64,"line":1,"col":1,"end_line":1,"end_col":65,"path":[0]},"secondary":[{"span":{"file":"errors-sig.nl","start":15,"end":37,"line":1,"col":16,"end_line":1,"end_col":38,"path":[0,2,1]},"label":"declared in signature here"}],"fixes":[{"title":"define val show-t in the module","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/missing-item","see":[]},"root_cause_id":"358be6"}
  {"schema":1,"code":"type/missing-item","severity":"error","message":"the module lacks val a, which its signature requires","span":{"file":"errors-sig.nl","start":0,"end":64,"line":1,"col":1,"end_line":1,"end_col":65,"path":[0]},"secondary":[{"span":{"file":"errors-sig.nl","start":43,"end":44,"line":1,"col":44,"end_line":1,"end_col":45,"path":[0,2,2]},"label":"declared in signature here"}],"fixes":[{"title":"define val a in the module","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/missing-item","see":[]},"root_cause_id":"358be6"}
  {"summary":{"errors":3,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Derived eq, compare and hash
  $ nl expand --format text --derive eq.nl
  (type point
    (record (x : int) (y : int))
    (derive eq compare hash))
  
  (fn equal-point ((a#1 : point) (b#1 : point)) : bool
    (and (Int.equal (. a#1 x) (. b#1 x)) (Int.equal (. a#1 y) (. b#1 y))))
  
  (fn compare-point ((a#2 : point) (b#2 : point)) : int
    (let ((c#2 (Int.compare (. a#2 x) (. b#2 x))))
      (if (<> c#2 0) c#2 (Int.compare (. a#2 y) (. b#2 y)))))
  
  (fn hash-fold-point ((st#3 : int) (v#3 : point)) : int
    (Hash.fold-int (Hash.fold-int st#3 (. v#3 x)) (. v#3 y)))
  
  (fn hash-point ((v#4 : point)) : int
    (Hash.finish (hash-fold-point Hash.init v#4)))
  
  (type (tree a)
    (| Leaf (Node (tree a) a (tree a)))
    (derive eq compare hash))
  
  (fn equal-tree ((equal-a#5 : (-> a a bool)) (a#5 : (tree a)) (b#5 : (tree a))) : bool
    (match (tuple a#5 b#5)
      ((tuple Leaf Leaf) true)
      ((tuple (Node x0#5 x1#5 x2#5) (Node y0#5 y1#5 y2#5))
       (and (equal-tree equal-a#5 x0#5 y0#5) (equal-a#5 x1#5 y1#5) (equal-tree equal-a#5 x2#5 y2#5)))
      (_ false)))
  
  (fn compare-tree ((compare-a#6 : (-> a a int)) (a#6 : (tree a)) (b#6 : (tree a))) : int
    (match (tuple a#6 b#6)
      ((tuple Leaf Leaf) 0)
      ((tuple (Node x0#6 x1#6 x2#6) (Node y0#6 y1#6 y2#6))
       (let ((c#6 (compare-tree compare-a#6 x0#6 y0#6)))
         (if (<> c#6 0)
           c#6
           (let ((c#6 (compare-a#6 x1#6 y1#6)))
             (if (<> c#6 0) c#6 (compare-tree compare-a#6 x2#6 y2#6))))))
      (_ (Int.compare (match a#6 (Leaf 0) ((Node _ _ _) 1)) (match b#6 (Leaf 0) ((Node _ _ _) 1))))))
  
  (fn hash-fold-tree ((hash-fold-a#7 : (-> int a int)) (st#7 : int) (v#7 : (tree a))) : int
    (match v#7
      (Leaf (Hash.fold-int st#7 0))
      ((Node x0#7 x1#7 x2#7)
       (hash-fold-tree hash-fold-a#7
         (hash-fold-a#7 (hash-fold-tree hash-fold-a#7 (Hash.fold-int st#7 1) x0#7) x1#7)
         x2#7))))
  
  (fn hash-tree ((hash-fold-a#8 : (-> int a int)) (v#8 : (tree a))) : int
    (Hash.finish (hash-fold-tree hash-fold-a#8 Hash.init v#8)))
  
  (type w
    (| (W (list int)))
    (derive eq))
  
  (fn equal-w ((a#9 : w) (b#9 : w)) : bool
    (match (tuple a#9 b#9)
      ((tuple (W x0#9) (W y0#9)) (List.equal Int.equal x0#9 y0#9))))
  
  (val same : bool
    (equal-point {x 1 y 2} {x 1 y 2}))
  $ nl emit --format text eq.nl
  type point = { x : int; y : int }
  
  let equal_point (a__1 : point) (b__1 : point) : bool =
    Int.equal a__1.x b__1.x && Int.equal a__1.y b__1.y
  
  let compare_point (a__2 : point) (b__2 : point) : int =
    let c__2 = Int.compare a__2.x b__2.x in
    if c__2 <> 0 then c__2 else Int.compare a__2.y b__2.y
  
  let hash_fold_point (st__3 : int) (v__3 : point) : int =
    Nl_rt.Hash.fold_int (Nl_rt.Hash.fold_int st__3 v__3.x) v__3.y
  
  let hash_point (v__4 : point) : int =
    Nl_rt.Hash.finish (hash_fold_point Nl_rt.Hash.init v__4)
  
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  
  let rec equal_tree : type a. (a -> a -> bool) -> a tree -> a tree -> bool =
   fun (equal_a__5 : a -> a -> bool) (a__5 : a tree) (b__5 : a tree) ->
    match (a__5, b__5) with
    | Leaf, Leaf -> true
    | Node (x0__5, x1__5, x2__5), Node (y0__5, y1__5, y2__5) ->
        equal_tree equal_a__5 x0__5 y0__5
        && equal_a__5 x1__5 y1__5
        && equal_tree equal_a__5 x2__5 y2__5
    | _ -> false
  
  let rec compare_tree : type a. (a -> a -> int) -> a tree -> a tree -> int =
   fun (compare_a__6 : a -> a -> int) (a__6 : a tree) (b__6 : a tree) ->
    match (a__6, b__6) with
    | Leaf, Leaf -> 0
    | Node (x0__6, x1__6, x2__6), Node (y0__6, y1__6, y2__6) ->
        let c__6 = compare_tree compare_a__6 x0__6 y0__6 in
        if c__6 <> 0 then c__6
        else begin
          let c__6 = compare_a__6 x1__6 y1__6 in
          if c__6 <> 0 then c__6 else compare_tree compare_a__6 x2__6 y2__6
        end
    | _ ->
        let t1 = match a__6 with Leaf -> 0 | Node (_, _, _) -> 1 in
        let t2 = match b__6 with Leaf -> 0 | Node (_, _, _) -> 1 in
        Int.compare t1 t2
  
  let rec hash_fold_tree : type a. (int -> a -> int) -> int -> a tree -> int =
   fun (hash_fold_a__7 : int -> a -> int) (st__7 : int) (v__7 : a tree) ->
    match v__7 with
    | Leaf -> Nl_rt.Hash.fold_int st__7 0
    | Node (x0__7, x1__7, x2__7) ->
        hash_fold_tree hash_fold_a__7
          (hash_fold_a__7
             (hash_fold_tree hash_fold_a__7 (Nl_rt.Hash.fold_int st__7 1) x0__7)
             x1__7)
          x2__7
  
  let hash_tree (hash_fold_a__8 : int -> 'a -> int) (v__8 : 'a tree) : int =
    Nl_rt.Hash.finish (hash_fold_tree hash_fold_a__8 Nl_rt.Hash.init v__8)
  
  type w = W of int list
  
  let equal_w (a__9 : w) (b__9 : w) : bool =
    match (a__9, b__9) with W x0__9, W y0__9 -> List.equal Int.equal x0__9 y0__9
  
  let same : bool = equal_point { x = 1; y = 2 } { x = 1; y = 2 }

Derived yojson and sexp: the generated forms, then the emitted OCaml
  $ nl expand --format text --derive json.nl
  (type point
    (record (x : int)
      (y : int (default 0))
      (z : string (key "zed") (default ""))
      (f : (-> int int) (opaque) (default (lambda ((n : int)) n))))
    (derive yojson))
  
  (fn point-to-yojson ((v#1 : point)) : Yojson.Safe.t
    (Yojson.Safe.make
      (Yojson.Safe.Assoc
        [(tuple "x" (Yojson.Safe.make (Yojson.Safe.Int (. v#1 x))))
         (tuple "y" (Yojson.Safe.make (Yojson.Safe.Int (. v#1 y))))
         (tuple "zed" (Yojson.Safe.make (Yojson.Safe.String (. v#1 z))))])))
  
  (fn point-of-yojson ((j#2 : Yojson.Safe.t)) : (result point (| (Json_error string)))
    (match (Yojson.Safe.view j#2)
      ((Yojson.Safe.Assoc kvs#2)
       (let? ((f-x#2 (match (Yojson.Safe.member? "x" kvs#2)
                       ((Some j-x#2)
                        (match (Yojson.Safe.view j-x#2)
                          ((Yojson.Safe.Int n#2) (Ok n#2))
                          (_ (Error (Json_error "expected int")))))
                       (None (Error (Json_error "point: missing field x")))))
              (f-y#2 (match (Yojson.Safe.member? "y" kvs#2)
                       ((Some j-y#2)
                        (match (Yojson.Safe.view j-y#2)
                          ((Yojson.Safe.Int n#2) (Ok n#2))
                          (_ (Error (Json_error "expected int")))))
                       (None (Ok 0))))
              (f-z#2 (match (Yojson.Safe.member? "zed" kvs#2)
                       ((Some j-z#2)
                        (match (Yojson.Safe.view j-z#2)
                          ((Yojson.Safe.String s#2) (Ok s#2))
                          (_ (Error (Json_error "expected string")))))
                       (None (Ok ""))))
              (f-f#2 (Ok (lambda ((n : int)) n))))
         (Ok {x f-x#2 y f-y#2 z f-z#2 f f-f#2})))
      (_ (Error (Json_error "point: expected object")))))
  
  (type shape
    (| (Circle float) (Rect float float) Empty)
    (derive yojson))
  
  (fn shape-to-yojson ((v#3 : shape)) : Yojson.Safe.t
    (match v#3
      ((Circle x0#3)
       (Yojson.Safe.make
         (Yojson.Safe.List
           [(Yojson.Safe.make (Yojson.Safe.String "Circle"))
            (Yojson.Safe.make (Yojson.Safe.Float x0#3))])))
      ((Rect x0#3 x1#3)
       (Yojson.Safe.make
         (Yojson.Safe.List
           [(Yojson.Safe.make (Yojson.Safe.String "Rect"))
            (Yojson.Safe.make (Yojson.Safe.Float x0#3))
            (Yojson.Safe.make (Yojson.Safe.Float x1#3))])))
      (Empty
        (Yojson.Safe.make (Yojson.Safe.List [(Yojson.Safe.make (Yojson.Safe.String "Empty"))])))))
  
  (fn shape-of-yojson ((j#4 : Yojson.Safe.t)) : (result shape (| (Json_error string)))
    (match (Yojson.Safe.view j#4)
      ((Yojson.Safe.List items#4)
       (match items#4
         ([] (Error (Json_error "shape: expected constructor")))
         ((:: tag#4 args#4)
          (match (Yojson.Safe.view tag#4)
            ((Yojson.Safe.String "Circle")
             (match args#4
               ([a0#4]
                (let?
                  ((x0#4 (match (Yojson.Safe.view a0#4)
                           ((Yojson.Safe.Float n#4) (Ok n#4))
                           ((Yojson.Safe.Int n#4) (Ok (Int.to_float n#4)))
                           (_ (Error (Json_error "expected float"))))))
                  (Ok (Circle x0#4))))
               (_ (Error (Json_error "shape: wrong number of arguments for Circle")))))
            ((Yojson.Safe.String "Rect")
             (match args#4
               ([a0#4 a1#4]
                (let? ((x0#4 (match (Yojson.Safe.view a0#4)
                               ((Yojson.Safe.Float n#4) (Ok n#4))
                               ((Yojson.Safe.Int n#4) (Ok (Int.to_float n#4)))
                               (_ (Error (Json_error "expected float")))))
                       (x1#4 (match (Yojson.Safe.view a1#4)
                               ((Yojson.Safe.Float n#4) (Ok n#4))
                               ((Yojson.Safe.Int n#4) (Ok (Int.to_float n#4)))
                               (_ (Error (Json_error "expected float"))))))
                  (Ok (Rect x0#4 x1#4))))
               (_ (Error (Json_error "shape: wrong number of arguments for Rect")))))
            ((Yojson.Safe.String "Empty")
             (match args#4
               ([] (Ok Empty))
               (_ (Error (Json_error "shape: wrong number of arguments for Empty")))))
            ((Yojson.Safe.String s#4) (Error (Json_error (^ "shape: unknown constructor " s#4))))
            (_ (Error (Json_error "shape: expected constructor")))))))
      (_ (Error (Json_error "shape: expected constructor")))))
  
  (type (tree a)
    (| Leaf (Node (tree a) a (tree a)))
    (derive yojson))
  
  (fn tree-to-yojson ((a-to-yojson#5 : (-> a Yojson.Safe.t)) (v#5 : (tree a))) : Yojson.Safe.t
    (match v#5
      (Leaf (Yojson.Safe.make (Yojson.Safe.List [(Yojson.Safe.make (Yojson.Safe.String "Leaf"))])))
      ((Node x0#5 x1#5 x2#5)
       (Yojson.Safe.make
         (Yojson.Safe.List
           [(Yojson.Safe.make (Yojson.Safe.String "Node"))
            (tree-to-yojson a-to-yojson#5 x0#5)
            (a-to-yojson#5 x1#5)
            (tree-to-yojson a-to-yojson#5 x2#5)])))))
  
  (fn tree-of-yojson
    ((a-of-yojson#6 : (-> Yojson.Safe.t (result a (| (Json_error string))))) (j#6 : Yojson.Safe.t))
    :
    (result (tree a) (| (Json_error string)))
    (match (Yojson.Safe.view j#6)
      ((Yojson.Safe.List items#6)
       (match items#6
         ([] (Error (Json_error "tree: expected constructor")))
         ((:: tag#6 args#6)
          (match (Yojson.Safe.view tag#6)
            ((Yojson.Safe.String "Leaf")
             (match args#6
               ([] (Ok Leaf))
               (_ (Error (Json_error "tree: wrong number of arguments for Leaf")))))
            ((Yojson.Safe.String "Node")
             (match args#6
               ([a0#6 a1#6 a2#6]
                (let? ((x0#6 (tree-of-yojson a-of-yojson#6 a0#6))
                       (x1#6 (a-of-yojson#6 a1#6))
                       (x2#6 (tree-of-yojson a-of-yojson#6 a2#6)))
                  (Ok (Node x0#6 x1#6 x2#6))))
               (_ (Error (Json_error "tree: wrong number of arguments for Node")))))
            ((Yojson.Safe.String s#6) (Error (Json_error (^ "tree: unknown constructor " s#6))))
            (_ (Error (Json_error "tree: expected constructor")))))))
      (_ (Error (Json_error "tree: expected constructor")))))
  
  (type misc
    (record (o : (option int)) (t : (tuple int bool)) (l : (list int)))
    (derive yojson))
  
  (fn misc-to-yojson ((v#7 : misc)) : Yojson.Safe.t
    (Yojson.Safe.make
      (Yojson.Safe.Assoc
        [(tuple "o"
           ((lambda ((x#7 : (option int)))
              (match x#7
                (None (Yojson.Safe.make Yojson.Safe.Null))
                ((Some y#7) (Yojson.Safe.make (Yojson.Safe.Int y#7)))))
            (. v#7 o)))
         (tuple "t"
           ((lambda ((x#7 : (tuple int bool)))
              (let (((tuple y0#7 y1#7) x#7))
                (Yojson.Safe.make
                  (Yojson.Safe.List
                    [(Yojson.Safe.make (Yojson.Safe.Int y0#7))
                     (Yojson.Safe.make (Yojson.Safe.Bool y1#7))]))))
            (. v#7 t)))
         (tuple "l"
           ((lambda ((x#7 : (list int)))
              (Yojson.Safe.make
                (Yojson.Safe.List
                  (List.map (lambda ((x#7 : int)) (Yojson.Safe.make (Yojson.Safe.Int x#7))) x#7))))
            (. v#7 l)))])))
  
  (fn misc-of-yojson ((j#8 : Yojson.Safe.t)) : (result misc (| (Json_error string)))
    (match (Yojson.Safe.view j#8)
      ((Yojson.Safe.Assoc kvs#8)
       (let? ((f-o#8 (match (Yojson.Safe.member? "o" kvs#8)
                       ((Some j-o#8)
                        ((lambda ((j#8 : Yojson.Safe.t))
                           (match (Yojson.Safe.view j#8)
                             (Yojson.Safe.Null (Ok None))
                             (_
                               (let?
                                 ((y#8 (match (Yojson.Safe.view j#8)
                                         ((Yojson.Safe.Int n#8) (Ok n#8))
                                         (_ (Error (Json_error "expected int"))))))
                                 (Ok (Some y#8))))))
                         j-o#8))
                       (None (Error (Json_error "misc: missing field o")))))
              (f-t#8 (match (Yojson.Safe.member? "t" kvs#8)
                       ((Some j-t#8)
                        ((lambda ((j#8 : Yojson.Safe.t))
                           (match (Yojson.Safe.view j#8)
                             ((Yojson.Safe.List items#8)
                              (match items#8
                                ([a0#8 a1#8]
                                 (let? ((y0#8 (match (Yojson.Safe.view a0#8)
                                                ((Yojson.Safe.Int n#8) (Ok n#8))
                                                (_ (Error (Json_error "expected int")))))
                                        (y1#8 (match (Yojson.Safe.view a1#8)
                                                ((Yojson.Safe.Bool n#8) (Ok n#8))
                                                (_ (Error (Json_error "expected bool"))))))
                                   (Ok (tuple y0#8 y1#8))))
                                (_ (Error (Json_error "expected tuple")))))
                             (_ (Error (Json_error "expected tuple")))))
                         j-t#8))
                       (None (Error (Json_error "misc: missing field t")))))
              (f-l#8 (match (Yojson.Safe.member? "l" kvs#8)
                       ((Some j-l#8)
                        ((lambda ((j#8 : Yojson.Safe.t))
                           (match (Yojson.Safe.view j#8)
                             ((Yojson.Safe.List items#8)
                              (letrec
                                ((go#8 (xs#8)
                                   (match xs#8
                                     ([] (Ok []))
                                     ((:: h#8 tl#8)
                                      (let? ((h2#8 (match (Yojson.Safe.view h#8)
                                                     ((Yojson.Safe.Int n#8) (Ok n#8))
                                                     (_ (Error (Json_error "expected int")))))
                                             (t2#8 (go#8 tl#8)))
                                        (Ok (:: h2#8 t2#8)))))))
                                (go#8 items#8)))
                             (_ (Error (Json_error "expected list")))))
                         j-l#8))
                       (None (Error (Json_error "misc: missing field l"))))))
         (Ok {o f-o#8 t f-t#8 l f-l#8})))
      (_ (Error (Json_error "misc: expected object")))))
  
  (val j : Yojson.Safe.t
    (shape-to-yojson (Circle 3.0)))
  $ nl emit --format text json.nl
  type point = { x : int; y : int; z : string; f : int -> int }
  
  let point_to_yojson (v__1 : point) : Yojson.Safe.t =
    Nl_rt.Json.make
      (Nl_rt.Json.Assoc
         [
           ("x", Nl_rt.Json.make (Nl_rt.Json.Int v__1.x));
           ("y", Nl_rt.Json.make (Nl_rt.Json.Int v__1.y));
           ("zed", Nl_rt.Json.make (Nl_rt.Json.String v__1.z));
         ])
  
  let point_of_yojson (j__2 : Yojson.Safe.t) :
      (point, [ `Json_error of string ]) result =
    match Nl_rt.Json.view j__2 with
    | Nl_rt.Json.Assoc kvs__2 ->
        Result.bind
          (match Nl_rt.Json.member "x" kvs__2 with
          | Some j_x__2 -> begin
              match Nl_rt.Json.view j_x__2 with
              | Nl_rt.Json.Int n__2 -> Ok n__2
              | _ -> Error (`Json_error "expected int")
            end
          | None -> Error (`Json_error "point: missing field x"))
          (fun f_x__2 ->
            Result.bind
              (match Nl_rt.Json.member "y" kvs__2 with
              | Some j_y__2 -> begin
                  match Nl_rt.Json.view j_y__2 with
                  | Nl_rt.Json.Int n__2 -> Ok n__2
                  | _ -> Error (`Json_error "expected int")
                end
              | None -> Ok 0)
              (fun f_y__2 ->
                Result.bind
                  (match Nl_rt.Json.member "zed" kvs__2 with
                  | Some j_z__2 -> begin
                      match Nl_rt.Json.view j_z__2 with
                      | Nl_rt.Json.String s__2 -> Ok s__2
                      | _ -> Error (`Json_error "expected string")
                    end
                  | None -> Ok "")
                  (fun f_z__2 ->
                    Result.bind
                      (Ok (fun n -> n))
                      (fun f_f__2 ->
                        Ok { x = f_x__2; y = f_y__2; z = f_z__2; f = f_f__2 }))))
    | _ -> Error (`Json_error "point: expected object")
  
  type shape = Circle of float | Rect of float * float | Empty
  
  let shape_to_yojson (v__3 : shape) : Yojson.Safe.t =
    match v__3 with
    | Circle x0__3 ->
        Nl_rt.Json.make
          (Nl_rt.Json.List
             [
               Nl_rt.Json.make (Nl_rt.Json.String "Circle");
               Nl_rt.Json.make (Nl_rt.Json.Float x0__3);
             ])
    | Rect (x0__3, x1__3) ->
        Nl_rt.Json.make
          (Nl_rt.Json.List
             [
               Nl_rt.Json.make (Nl_rt.Json.String "Rect");
               Nl_rt.Json.make (Nl_rt.Json.Float x0__3);
               Nl_rt.Json.make (Nl_rt.Json.Float x1__3);
             ])
    | Empty ->
        Nl_rt.Json.make
          (Nl_rt.Json.List [ Nl_rt.Json.make (Nl_rt.Json.String "Empty") ])
  
  let shape_of_yojson (j__4 : Yojson.Safe.t) :
      (shape, [ `Json_error of string ]) result =
    match Nl_rt.Json.view j__4 with
    | Nl_rt.Json.List items__4 -> begin
        match items__4 with
        | [] -> Error (`Json_error "shape: expected constructor")
        | tag__4 :: args__4 -> begin
            match Nl_rt.Json.view tag__4 with
            | Nl_rt.Json.String "Circle" -> begin
                match args__4 with
                | [ a0__4 ] ->
                    Result.bind
                      (match Nl_rt.Json.view a0__4 with
                      | Nl_rt.Json.Float n__4 -> Ok n__4
                      | Nl_rt.Json.Int n__4 -> Ok (Int.to_float n__4)
                      | _ -> Error (`Json_error "expected float"))
                      (fun x0__4 -> Ok (Circle x0__4))
                | _ ->
                    Error
                      (`Json_error "shape: wrong number of arguments for Circle")
              end
            | Nl_rt.Json.String "Rect" -> begin
                match args__4 with
                | [ a0__4; a1__4 ] ->
                    Result.bind
                      (match Nl_rt.Json.view a0__4 with
                      | Nl_rt.Json.Float n__4 -> Ok n__4
                      | Nl_rt.Json.Int n__4 -> Ok (Int.to_float n__4)
                      | _ -> Error (`Json_error "expected float"))
                      (fun x0__4 ->
                        Result.bind
                          (match Nl_rt.Json.view a1__4 with
                          | Nl_rt.Json.Float n__4 -> Ok n__4
                          | Nl_rt.Json.Int n__4 -> Ok (Int.to_float n__4)
                          | _ -> Error (`Json_error "expected float"))
                          (fun x1__4 -> Ok (Rect (x0__4, x1__4))))
                | _ ->
                    Error
                      (`Json_error "shape: wrong number of arguments for Rect")
              end
            | Nl_rt.Json.String "Empty" -> begin
                match args__4 with
                | [] -> Ok Empty
                | _ ->
                    Error
                      (`Json_error "shape: wrong number of arguments for Empty")
              end
            | Nl_rt.Json.String s__4 ->
                Error (`Json_error ("shape: unknown constructor " ^ s__4))
            | _ -> Error (`Json_error "shape: expected constructor")
          end
      end
    | _ -> Error (`Json_error "shape: expected constructor")
  
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  
  let rec tree_to_yojson : type a. (a -> Yojson.Safe.t) -> a tree -> Yojson.Safe.t
      =
   fun (a_to_yojson__5 : a -> Yojson.Safe.t) (v__5 : a tree) ->
    match v__5 with
    | Leaf ->
        Nl_rt.Json.make
          (Nl_rt.Json.List [ Nl_rt.Json.make (Nl_rt.Json.String "Leaf") ])
    | Node (x0__5, x1__5, x2__5) ->
        Nl_rt.Json.make
          (Nl_rt.Json.List
             (let t1 = Nl_rt.Json.make (Nl_rt.Json.String "Node") in
              let t2 = tree_to_yojson a_to_yojson__5 x0__5 in
              let t3 = a_to_yojson__5 x1__5 in
              let t4 = tree_to_yojson a_to_yojson__5 x2__5 in
              [ t1; t2; t3; t4 ]))
  
  let rec tree_of_yojson : type a.
      (Yojson.Safe.t -> (a, [ `Json_error of string ]) result) ->
      Yojson.Safe.t ->
      (a tree, [ `Json_error of string ]) result =
   fun (a_of_yojson__6 : Yojson.Safe.t -> (a, [ `Json_error of string ]) result)
       (j__6 : Yojson.Safe.t) ->
    match Nl_rt.Json.view j__6 with
    | Nl_rt.Json.List items__6 -> begin
        match items__6 with
        | [] -> Error (`Json_error "tree: expected constructor")
        | tag__6 :: args__6 -> begin
            match Nl_rt.Json.view tag__6 with
            | Nl_rt.Json.String "Leaf" -> begin
                match args__6 with
                | [] -> Ok Leaf
                | _ ->
                    Error (`Json_error "tree: wrong number of arguments for Leaf")
              end
            | Nl_rt.Json.String "Node" -> begin
                match args__6 with
                | [ a0__6; a1__6; a2__6 ] ->
                    Result.bind (tree_of_yojson a_of_yojson__6 a0__6)
                      (fun x0__6 ->
                        Result.bind (a_of_yojson__6 a1__6) (fun x1__6 ->
                            Result.bind (tree_of_yojson a_of_yojson__6 a2__6)
                              (fun x2__6 -> Ok (Node (x0__6, x1__6, x2__6)))))
                | _ ->
                    Error (`Json_error "tree: wrong number of arguments for Node")
              end
            | Nl_rt.Json.String s__6 ->
                Error (`Json_error ("tree: unknown constructor " ^ s__6))
            | _ -> Error (`Json_error "tree: expected constructor")
          end
      end
    | _ -> Error (`Json_error "tree: expected constructor")
  
  type misc = { o : int option; t : int * bool; l : int list }
  
  let misc_to_yojson (v__7 : misc) : Yojson.Safe.t =
    Nl_rt.Json.make
      (Nl_rt.Json.Assoc
         (let t1 =
            ( "o",
              (fun x__7 ->
                match x__7 with
                | None -> Nl_rt.Json.make Nl_rt.Json.Null
                | Some y__7 -> Nl_rt.Json.make (Nl_rt.Json.Int y__7))
                v__7.o )
          in
          let t2 =
            ( "t",
              (fun x__7 ->
                let y0__7, y1__7 = x__7 in
                Nl_rt.Json.make
                  (Nl_rt.Json.List
                     [
                       Nl_rt.Json.make (Nl_rt.Json.Int y0__7);
                       Nl_rt.Json.make (Nl_rt.Json.Bool y1__7);
                     ]))
                v__7.t )
          in
          let t3 =
            ( "l",
              (fun x__7 ->
                Nl_rt.Json.make
                  (Nl_rt.Json.List
                     (List.map
                        (fun x__7 -> Nl_rt.Json.make (Nl_rt.Json.Int x__7))
                        x__7)))
                v__7.l )
          in
          [ t1; t2; t3 ]))
  
  let misc_of_yojson (j__8 : Yojson.Safe.t) :
      (misc, [ `Json_error of string ]) result =
    match Nl_rt.Json.view j__8 with
    | Nl_rt.Json.Assoc kvs__8 ->
        Result.bind
          (match Nl_rt.Json.member "o" kvs__8 with
          | Some j_o__8 ->
              (fun j__8 ->
                match Nl_rt.Json.view j__8 with
                | Nl_rt.Json.Null -> Ok None
                | _ ->
                    Result.bind
                      (match Nl_rt.Json.view j__8 with
                      | Nl_rt.Json.Int n__8 -> Ok n__8
                      | _ -> Error (`Json_error "expected int"))
                      (fun y__8 -> Ok (Some y__8)))
                j_o__8
          | None -> Error (`Json_error "misc: missing field o"))
          (fun f_o__8 ->
            Result.bind
              (match Nl_rt.Json.member "t" kvs__8 with
              | Some j_t__8 ->
                  (fun j__8 ->
                    match Nl_rt.Json.view j__8 with
                    | Nl_rt.Json.List items__8 -> begin
                        match items__8 with
                        | [ a0__8; a1__8 ] ->
                            Result.bind
                              (match Nl_rt.Json.view a0__8 with
                              | Nl_rt.Json.Int n__8 -> Ok n__8
                              | _ -> Error (`Json_error "expected int"))
                              (fun y0__8 ->
                                Result.bind
                                  (match Nl_rt.Json.view a1__8 with
                                  | Nl_rt.Json.Bool n__8 -> Ok n__8
                                  | _ -> Error (`Json_error "expected bool"))
                                  (fun y1__8 -> Ok (y0__8, y1__8)))
                        | _ -> Error (`Json_error "expected tuple")
                      end
                    | _ -> Error (`Json_error "expected tuple"))
                    j_t__8
              | None -> Error (`Json_error "misc: missing field t"))
              (fun f_t__8 ->
                Result.bind
                  (match Nl_rt.Json.member "l" kvs__8 with
                  | Some j_l__8 ->
                      (fun j__8 ->
                        match Nl_rt.Json.view j__8 with
                        | Nl_rt.Json.List items__8 ->
                            let rec go__8 xs__8 =
                              match xs__8 with
                              | [] -> Ok []
                              | h__8 :: tl__8 ->
                                  Result.bind
                                    (match Nl_rt.Json.view h__8 with
                                    | Nl_rt.Json.Int n__8 -> Ok n__8
                                    | _ -> Error (`Json_error "expected int"))
                                    (fun h2__8 ->
                                      Result.bind (go__8 tl__8) (fun t2__8 ->
                                          Ok (h2__8 :: t2__8)))
                            in
                            go__8 items__8
                        | _ -> Error (`Json_error "expected list"))
                        j_l__8
                  | None -> Error (`Json_error "misc: missing field l"))
                  (fun f_l__8 -> Ok { o = f_o__8; t = f_t__8; l = f_l__8 })))
    | _ -> Error (`Json_error "misc: expected object")
  
  let j : Yojson.Safe.t = shape_to_yojson (Circle 3.0)
  $ nl expand --format text --derive sexp.nl
  (type point
    (record (x : int) (y : int (default 0)))
    (derive sexp))
  
  (fn point-to-sexp ((v#1 : point)) : Sexp.t
    (Sexp.List
      [(Sexp.List [(Sexp.Atom "x") (Sexp.Atom (Int.to_string (. v#1 x)))])
       (Sexp.List [(Sexp.Atom "y") (Sexp.Atom (Int.to_string (. v#1 y)))])]))
  
  (fn point-of-sexp ((j#2 : Sexp.t)) : (result point (| (Sexp_error string)))
    (match j#2
      ((Sexp.List kvs#2)
       (let? ((f-x#2 (match (Sexp.field? "x" kvs#2)
                       ((Some j-x#2)
                        (match j-x#2
                          ((Sexp.Atom s#2)
                           (match (Int.of_string? s#2)
                             ((Some n#2) (Ok n#2))
                             (None (Error (Sexp_error "expected int")))))
                          (_ (Error (Sexp_error "expected int")))))
                       (None (Error (Sexp_error "point: missing field x")))))
              (f-y#2 (match (Sexp.field? "y" kvs#2)
                       ((Some j-y#2)
                        (match j-y#2
                          ((Sexp.Atom s#2)
                           (match (Int.of_string? s#2)
                             ((Some n#2) (Ok n#2))
                             (None (Error (Sexp_error "expected int")))))
                          (_ (Error (Sexp_error "expected int")))))
                       (None (Ok 0)))))
         (Ok {x f-x#2 y f-y#2})))
      (_ (Error (Sexp_error "point: expected list")))))
  
  (type shape
    (| (Circle float) (Rect float float) Empty)
    (derive sexp))
  
  (fn shape-to-sexp ((v#3 : shape)) : Sexp.t
    (match v#3
      ((Circle x0#3) (Sexp.List [(Sexp.Atom "Circle") (Sexp.Atom (Float.to_string x0#3))]))
      ((Rect x0#3 x1#3)
       (Sexp.List
         [(Sexp.Atom "Rect") (Sexp.Atom (Float.to_string x0#3)) (Sexp.Atom (Float.to_string x1#3))]))
      (Empty (Sexp.Atom "Empty"))))
  
  (fn shape-of-sexp ((j#4 : Sexp.t)) : (result shape (| (Sexp_error string)))
    (match j#4
      ((Sexp.Atom tag#4)
       (match tag#4
         ("Circle" (Error (Sexp_error "shape: wrong number of arguments for Circle")))
         ("Rect" (Error (Sexp_error "shape: wrong number of arguments for Rect")))
         ("Empty" (Ok Empty))
         (_ (Error (Sexp_error (^ "shape: unknown constructor " tag#4))))))
      ((Sexp.List (:: (Sexp.Atom tag#4) args#4))
       (match tag#4
         ("Circle" (match args#4
                     ([a0#4]
                      (let?
                        ((x0#4 (match a0#4
                                 ((Sexp.Atom s#4)
                                  (match (Float.of_string? s#4)
                                    ((Some n#4) (Ok n#4))
                                    (None (Error (Sexp_error "expected float")))))
                                 (_ (Error (Sexp_error "expected float"))))))
                        (Ok (Circle x0#4))))
                     (_ (Error (Sexp_error "shape: wrong number of arguments for Circle")))))
         ("Rect" (match args#4
                   ([a0#4 a1#4]
                    (let? ((x0#4 (match a0#4
                                   ((Sexp.Atom s#4)
                                    (match (Float.of_string? s#4)
                                      ((Some n#4) (Ok n#4))
                                      (None (Error (Sexp_error "expected float")))))
                                   (_ (Error (Sexp_error "expected float")))))
                           (x1#4 (match a1#4
                                   ((Sexp.Atom s#4)
                                    (match (Float.of_string? s#4)
                                      ((Some n#4) (Ok n#4))
                                      (None (Error (Sexp_error "expected float")))))
                                   (_ (Error (Sexp_error "expected float"))))))
                      (Ok (Rect x0#4 x1#4))))
                   (_ (Error (Sexp_error "shape: wrong number of arguments for Rect")))))
         ("Empty" (match args#4
                    ([] (Ok Empty))
                    (_ (Error (Sexp_error "shape: wrong number of arguments for Empty")))))
         (_ (Error (Sexp_error (^ "shape: unknown constructor " tag#4))))))
      (_ (Error (Sexp_error "shape: expected constructor")))))
  
  (type (tree a)
    (| Leaf (Node (tree a) a (tree a)))
    (derive sexp))
  
  (fn tree-to-sexp ((a-to-sexp#5 : (-> a Sexp.t)) (v#5 : (tree a))) : Sexp.t
    (match v#5
      (Leaf (Sexp.Atom "Leaf"))
      ((Node x0#5 x1#5 x2#5)
       (Sexp.List
         [(Sexp.Atom "Node")
          (tree-to-sexp a-to-sexp#5 x0#5)
          (a-to-sexp#5 x1#5)
          (tree-to-sexp a-to-sexp#5 x2#5)]))))
  
  (fn tree-of-sexp ((a-of-sexp#6 : (-> Sexp.t (result a (| (Sexp_error string))))) (j#6 : Sexp.t)) :
    (result (tree a) (| (Sexp_error string)))
    (match j#6
      ((Sexp.Atom tag#6)
       (match tag#6
         ("Leaf" (Ok Leaf))
         ("Node" (Error (Sexp_error "tree: wrong number of arguments for Node")))
         (_ (Error (Sexp_error (^ "tree: unknown constructor " tag#6))))))
      ((Sexp.List (:: (Sexp.Atom tag#6) args#6))
       (match tag#6
         ("Leaf" (match args#6
                   ([] (Ok Leaf))
                   (_ (Error (Sexp_error "tree: wrong number of arguments for Leaf")))))
         ("Node" (match args#6
                   ([a0#6 a1#6 a2#6]
                    (let? ((x0#6 (tree-of-sexp a-of-sexp#6 a0#6))
                           (x1#6 (a-of-sexp#6 a1#6))
                           (x2#6 (tree-of-sexp a-of-sexp#6 a2#6)))
                      (Ok (Node x0#6 x1#6 x2#6))))
                   (_ (Error (Sexp_error "tree: wrong number of arguments for Node")))))
         (_ (Error (Sexp_error (^ "tree: unknown constructor " tag#6))))))
      (_ (Error (Sexp_error "tree: expected constructor")))))
  
  (type misc
    (record (o : (option int)) (t : (tuple int bool)) (l : (list int)))
    (derive sexp))
  
  (fn misc-to-sexp ((v#7 : misc)) : Sexp.t
    (Sexp.List
      [(Sexp.List
         [(Sexp.Atom "o")
          ((lambda ((x#7 : (option int)))
             (match x#7
               (None (Sexp.List []))
               ((Some y#7) (Sexp.List [(Sexp.Atom (Int.to_string y#7))]))))
           (. v#7 o))])
       (Sexp.List
         [(Sexp.Atom "t")
          ((lambda ((x#7 : (tuple int bool)))
             (let (((tuple y0#7 y1#7) x#7))
               (Sexp.List [(Sexp.Atom (Int.to_string y0#7)) (Sexp.Atom (Bool.to-string y1#7))])))
           (. v#7 t))])
       (Sexp.List
         [(Sexp.Atom "l")
          ((lambda ((x#7 : (list int)))
             (Sexp.List (List.map (lambda ((x#7 : int)) (Sexp.Atom (Int.to_string x#7))) x#7)))
           (. v#7 l))])]))
  
  (fn misc-of-sexp ((j#8 : Sexp.t)) : (result misc (| (Sexp_error string)))
    (match j#8
      ((Sexp.List kvs#8)
       (let? ((f-o#8 (match (Sexp.field? "o" kvs#8)
                       ((Some j-o#8)
                        ((lambda ((j#8 : Sexp.t))
                           (match j#8
                             ((Sexp.List []) (Ok None))
                             ((Sexp.List [a#8])
                              (let?
                                ((y#8 (match a#8
                                        ((Sexp.Atom s#8)
                                         (match (Int.of_string? s#8)
                                           ((Some n#8) (Ok n#8))
                                           (None (Error (Sexp_error "expected int")))))
                                        (_ (Error (Sexp_error "expected int"))))))
                                (Ok (Some y#8))))
                             (_ (Error (Sexp_error "expected option")))))
                         j-o#8))
                       (None (Error (Sexp_error "misc: missing field o")))))
              (f-t#8 (match (Sexp.field? "t" kvs#8)
                       ((Some j-t#8)
                        ((lambda ((j#8 : Sexp.t))
                           (match j#8
                             ((Sexp.List items#8)
                              (match items#8
                                ([a0#8 a1#8]
                                 (let? ((y0#8 (match a0#8
                                                ((Sexp.Atom s#8)
                                                 (match (Int.of_string? s#8)
                                                   ((Some n#8) (Ok n#8))
                                                   (None (Error (Sexp_error "expected int")))))
                                                (_ (Error (Sexp_error "expected int")))))
                                        (y1#8 (match a1#8
                                                ((Sexp.Atom s#8)
                                                 (match s#8
                                                   ("true" (Ok true))
                                                   ("false" (Ok false))
                                                   (_ (Error (Sexp_error "expected bool")))))
                                                (_ (Error (Sexp_error "expected bool"))))))
                                   (Ok (tuple y0#8 y1#8))))
                                (_ (Error (Sexp_error "expected tuple")))))
                             (_ (Error (Sexp_error "expected tuple")))))
                         j-t#8))
                       (None (Error (Sexp_error "misc: missing field t")))))
              (f-l#8 (match (Sexp.field? "l" kvs#8)
                       ((Some j-l#8)
                        ((lambda ((j#8 : Sexp.t))
                           (match j#8
                             ((Sexp.List items#8)
                              (letrec
                                ((go#8 (xs#8)
                                   (match xs#8
                                     ([] (Ok []))
                                     ((:: h#8 tl#8)
                                      (let? ((h2#8 (match h#8
                                                     ((Sexp.Atom s#8)
                                                      (match (Int.of_string? s#8)
                                                        ((Some n#8) (Ok n#8))
                                                        (None (Error (Sexp_error "expected int")))))
                                                     (_ (Error (Sexp_error "expected int")))))
                                             (t2#8 (go#8 tl#8)))
                                        (Ok (:: h2#8 t2#8)))))))
                                (go#8 items#8)))
                             (_ (Error (Sexp_error "expected list")))))
                         j-l#8))
                       (None (Error (Sexp_error "misc: missing field l"))))))
         (Ok {o f-o#8 t f-t#8 l f-l#8})))
      (_ (Error (Sexp_error "misc: expected list")))))
  
  (val s : Sexp.t
    (shape-to-sexp (Circle 3.0)))
  $ nl emit --format text sexp.nl
  type point = { x : int; y : int }
  
  let point_to_sexp (v__1 : point) : Sexplib0.Sexp.t =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List
          [ Sexplib0.Sexp.Atom "x"; Sexplib0.Sexp.Atom (Int.to_string v__1.x) ];
        Sexplib0.Sexp.List
          [ Sexplib0.Sexp.Atom "y"; Sexplib0.Sexp.Atom (Int.to_string v__1.y) ];
      ]
  
  let point_of_sexp (j__2 : Sexplib0.Sexp.t) :
      (point, [ `Sexp_error of string ]) result =
    match j__2 with
    | Sexplib0.Sexp.List kvs__2 ->
        Result.bind
          (match Nl_rt.Sexp_dec.field "x" kvs__2 with
          | Some j_x__2 -> begin
              match j_x__2 with
              | Sexplib0.Sexp.Atom s__2 -> begin
                  match int_of_string_opt s__2 with
                  | Some n__2 -> Ok n__2
                  | None -> Error (`Sexp_error "expected int")
                end
              | _ -> Error (`Sexp_error "expected int")
            end
          | None -> Error (`Sexp_error "point: missing field x"))
          (fun f_x__2 ->
            Result.bind
              (match Nl_rt.Sexp_dec.field "y" kvs__2 with
              | Some j_y__2 -> begin
                  match j_y__2 with
                  | Sexplib0.Sexp.Atom s__2 -> begin
                      match int_of_string_opt s__2 with
                      | Some n__2 -> Ok n__2
                      | None -> Error (`Sexp_error "expected int")
                    end
                  | _ -> Error (`Sexp_error "expected int")
                end
              | None -> Ok 0)
              (fun f_y__2 -> Ok { x = f_x__2; y = f_y__2 }))
    | _ -> Error (`Sexp_error "point: expected list")
  
  type shape = Circle of float | Rect of float * float | Empty
  
  let shape_to_sexp (v__3 : shape) : Sexplib0.Sexp.t =
    match v__3 with
    | Circle x0__3 ->
        Sexplib0.Sexp.List
          [
            Sexplib0.Sexp.Atom "Circle";
            Sexplib0.Sexp.Atom (Nl_rt.Float.to_string x0__3);
          ]
    | Rect (x0__3, x1__3) ->
        Sexplib0.Sexp.List
          [
            Sexplib0.Sexp.Atom "Rect";
            Sexplib0.Sexp.Atom (Nl_rt.Float.to_string x0__3);
            Sexplib0.Sexp.Atom (Nl_rt.Float.to_string x1__3);
          ]
    | Empty -> Sexplib0.Sexp.Atom "Empty"
  
  let shape_of_sexp (j__4 : Sexplib0.Sexp.t) :
      (shape, [ `Sexp_error of string ]) result =
    match j__4 with
    | Sexplib0.Sexp.Atom tag__4 -> begin
        match tag__4 with
        | "Circle" ->
            Error (`Sexp_error "shape: wrong number of arguments for Circle")
        | "Rect" ->
            Error (`Sexp_error "shape: wrong number of arguments for Rect")
        | "Empty" -> Ok Empty
        | _ -> Error (`Sexp_error ("shape: unknown constructor " ^ tag__4))
      end
    | Sexplib0.Sexp.List (Sexplib0.Sexp.Atom tag__4 :: args__4) -> begin
        match tag__4 with
        | "Circle" -> begin
            match args__4 with
            | [ a0__4 ] ->
                Result.bind
                  (match a0__4 with
                  | Sexplib0.Sexp.Atom s__4 -> begin
                      match Nl_rt.Float.of_string_opt s__4 with
                      | Some n__4 -> Ok n__4
                      | None -> Error (`Sexp_error "expected float")
                    end
                  | _ -> Error (`Sexp_error "expected float"))
                  (fun x0__4 -> Ok (Circle x0__4))
            | _ ->
                Error (`Sexp_error "shape: wrong number of arguments for Circle")
          end
        | "Rect" -> begin
            match args__4 with
            | [ a0__4; a1__4 ] ->
                Result.bind
                  (match a0__4 with
                  | Sexplib0.Sexp.Atom s__4 -> begin
                      match Nl_rt.Float.of_string_opt s__4 with
                      | Some n__4 -> Ok n__4
                      | None -> Error (`Sexp_error "expected float")
                    end
                  | _ -> Error (`Sexp_error "expected float"))
                  (fun x0__4 ->
                    Result.bind
                      (match a1__4 with
                      | Sexplib0.Sexp.Atom s__4 -> begin
                          match Nl_rt.Float.of_string_opt s__4 with
                          | Some n__4 -> Ok n__4
                          | None -> Error (`Sexp_error "expected float")
                        end
                      | _ -> Error (`Sexp_error "expected float"))
                      (fun x1__4 -> Ok (Rect (x0__4, x1__4))))
            | _ -> Error (`Sexp_error "shape: wrong number of arguments for Rect")
          end
        | "Empty" -> begin
            match args__4 with
            | [] -> Ok Empty
            | _ ->
                Error (`Sexp_error "shape: wrong number of arguments for Empty")
          end
        | _ -> Error (`Sexp_error ("shape: unknown constructor " ^ tag__4))
      end
    | _ -> Error (`Sexp_error "shape: expected constructor")
  
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  
  let rec tree_to_sexp : type a.
      (a -> Sexplib0.Sexp.t) -> a tree -> Sexplib0.Sexp.t =
   fun (a_to_sexp__5 : a -> Sexplib0.Sexp.t) (v__5 : a tree) ->
    match v__5 with
    | Leaf -> Sexplib0.Sexp.Atom "Leaf"
    | Node (x0__5, x1__5, x2__5) ->
        Sexplib0.Sexp.List
          (let t1 = tree_to_sexp a_to_sexp__5 x0__5 in
           let t2 = a_to_sexp__5 x1__5 in
           let t3 = tree_to_sexp a_to_sexp__5 x2__5 in
           [ Sexplib0.Sexp.Atom "Node"; t1; t2; t3 ])
  
  let rec tree_of_sexp : type a.
      (Sexplib0.Sexp.t -> (a, [ `Sexp_error of string ]) result) ->
      Sexplib0.Sexp.t ->
      (a tree, [ `Sexp_error of string ]) result =
   fun (a_of_sexp__6 : Sexplib0.Sexp.t -> (a, [ `Sexp_error of string ]) result)
       (j__6 : Sexplib0.Sexp.t) ->
    match j__6 with
    | Sexplib0.Sexp.Atom tag__6 -> begin
        match tag__6 with
        | "Leaf" -> Ok Leaf
        | "Node" -> Error (`Sexp_error "tree: wrong number of arguments for Node")
        | _ -> Error (`Sexp_error ("tree: unknown constructor " ^ tag__6))
      end
    | Sexplib0.Sexp.List (Sexplib0.Sexp.Atom tag__6 :: args__6) -> begin
        match tag__6 with
        | "Leaf" -> begin
            match args__6 with
            | [] -> Ok Leaf
            | _ -> Error (`Sexp_error "tree: wrong number of arguments for Leaf")
          end
        | "Node" -> begin
            match args__6 with
            | [ a0__6; a1__6; a2__6 ] ->
                Result.bind (tree_of_sexp a_of_sexp__6 a0__6) (fun x0__6 ->
                    Result.bind (a_of_sexp__6 a1__6) (fun x1__6 ->
                        Result.bind (tree_of_sexp a_of_sexp__6 a2__6)
                          (fun x2__6 -> Ok (Node (x0__6, x1__6, x2__6)))))
            | _ -> Error (`Sexp_error "tree: wrong number of arguments for Node")
          end
        | _ -> Error (`Sexp_error ("tree: unknown constructor " ^ tag__6))
      end
    | _ -> Error (`Sexp_error "tree: expected constructor")
  
  type misc = { o : int option; t : int * bool; l : int list }
  
  let misc_to_sexp (v__7 : misc) : Sexplib0.Sexp.t =
    Sexplib0.Sexp.List
      (let t1 =
         Sexplib0.Sexp.List
           [
             Sexplib0.Sexp.Atom "o";
             (fun x__7 ->
               match x__7 with
               | None -> Sexplib0.Sexp.List []
               | Some y__7 ->
                   Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom (Int.to_string y__7) ])
               v__7.o;
           ]
       in
       let t2 =
         Sexplib0.Sexp.List
           [
             Sexplib0.Sexp.Atom "t";
             (fun x__7 ->
               let y0__7, y1__7 = x__7 in
               Sexplib0.Sexp.List
                 [
                   Sexplib0.Sexp.Atom (Int.to_string y0__7);
                   Sexplib0.Sexp.Atom (Bool.to_string y1__7);
                 ])
               v__7.t;
           ]
       in
       let t3 =
         Sexplib0.Sexp.List
           [
             Sexplib0.Sexp.Atom "l";
             (fun x__7 ->
               Sexplib0.Sexp.List
                 (List.map
                    (fun x__7 -> Sexplib0.Sexp.Atom (Int.to_string x__7))
                    x__7))
               v__7.l;
           ]
       in
       [ t1; t2; t3 ])
  
  let misc_of_sexp (j__8 : Sexplib0.Sexp.t) :
      (misc, [ `Sexp_error of string ]) result =
    match j__8 with
    | Sexplib0.Sexp.List kvs__8 ->
        Result.bind
          (match Nl_rt.Sexp_dec.field "o" kvs__8 with
          | Some j_o__8 ->
              (fun j__8 ->
                match j__8 with
                | Sexplib0.Sexp.List [] -> Ok None
                | Sexplib0.Sexp.List [ a__8 ] ->
                    Result.bind
                      (match a__8 with
                      | Sexplib0.Sexp.Atom s__8 -> begin
                          match int_of_string_opt s__8 with
                          | Some n__8 -> Ok n__8
                          | None -> Error (`Sexp_error "expected int")
                        end
                      | _ -> Error (`Sexp_error "expected int"))
                      (fun y__8 -> Ok (Some y__8))
                | _ -> Error (`Sexp_error "expected option"))
                j_o__8
          | None -> Error (`Sexp_error "misc: missing field o"))
          (fun f_o__8 ->
            Result.bind
              (match Nl_rt.Sexp_dec.field "t" kvs__8 with
              | Some j_t__8 ->
                  (fun j__8 ->
                    match j__8 with
                    | Sexplib0.Sexp.List items__8 -> begin
                        match items__8 with
                        | [ a0__8; a1__8 ] ->
                            Result.bind
                              (match a0__8 with
                              | Sexplib0.Sexp.Atom s__8 -> begin
                                  match int_of_string_opt s__8 with
                                  | Some n__8 -> Ok n__8
                                  | None -> Error (`Sexp_error "expected int")
                                end
                              | _ -> Error (`Sexp_error "expected int"))
                              (fun y0__8 ->
                                Result.bind
                                  (match a1__8 with
                                  | Sexplib0.Sexp.Atom s__8 -> begin
                                      match s__8 with
                                      | "true" -> Ok true
                                      | "false" -> Ok false
                                      | _ -> Error (`Sexp_error "expected bool")
                                    end
                                  | _ -> Error (`Sexp_error "expected bool"))
                                  (fun y1__8 -> Ok (y0__8, y1__8)))
                        | _ -> Error (`Sexp_error "expected tuple")
                      end
                    | _ -> Error (`Sexp_error "expected tuple"))
                    j_t__8
              | None -> Error (`Sexp_error "misc: missing field t"))
              (fun f_t__8 ->
                Result.bind
                  (match Nl_rt.Sexp_dec.field "l" kvs__8 with
                  | Some j_l__8 ->
                      (fun j__8 ->
                        match j__8 with
                        | Sexplib0.Sexp.List items__8 ->
                            let rec go__8 xs__8 =
                              match xs__8 with
                              | [] -> Ok []
                              | h__8 :: tl__8 ->
                                  Result.bind
                                    (match h__8 with
                                    | Sexplib0.Sexp.Atom s__8 -> begin
                                        match int_of_string_opt s__8 with
                                        | Some n__8 -> Ok n__8
                                        | None ->
                                            Error (`Sexp_error "expected int")
                                      end
                                    | _ -> Error (`Sexp_error "expected int"))
                                    (fun h2__8 ->
                                      Result.bind (go__8 tl__8) (fun t2__8 ->
                                          Ok (h2__8 :: t2__8)))
                            in
                            go__8 items__8
                        | _ -> Error (`Sexp_error "expected list"))
                        j_l__8
                  | None -> Error (`Sexp_error "misc: missing field l"))
                  (fun f_l__8 -> Ok { o = f_o__8; t = f_t__8; l = f_l__8 })))
    | _ -> Error (`Sexp_error "misc: expected list")
  
  let s : Sexplib0.Sexp.t = shape_to_sexp (Circle 3.0)

Serialisers reject an opaque field without a default and an error-row result
  $ nl check --format json --deterministic errors-serial.nl
  {"schema":1,"code":"expand/derive-attr","severity":"error","message":"opaque field f needs (default e)","explanation":"Derivers understand only the field attributes (key \"name\"), (default expr) and (opaque); anything else would be silently ignored.","span":{"file":"errors-serial.nl","start":27,"end":54,"line":1,"col":28,"end_line":1,"end_col":55,"path":[0,2,2]},"fixes":[{"title":"add (default e), the value the decoder supplies","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#expand/derive-attr","see":[]},"root_cause_id":"3c1a20"}
  {"schema":1,"code":"expand/derive-unsupported","severity":"error","message":"`sexp` cannot derive for field x : (result int (| (Bad))) (an error row); mark it (opaque)","explanation":"A deriver cannot see through references, atomics, mutexes, sendable wrappers, refinements or opaque prelude types; mark such a field (opaque) or write the function by hand.","span":{"file":"errors-serial.nl","start":90,"end":118,"line":3,"col":17,"end_line":3,"end_col":45,"path":[1,2,1]},"fixes":[{"title":"mark the field (opaque)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#expand/derive-unsupported","see":[]},"root_cause_id":"8d733b"}
  {"summary":{"errors":2,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Derived gen: the generated forms, then the emitted OCaml
  $ nl expand --format text --derive gen.nl
  (type point
    (record (x : int) (y : int))
    (derive gen))
  
  (val gen-point : (Gen.t point)
    (Gen.map (lambda ((p#1 : (tuple int int))) (let (((tuple x0#1 x1#1) p#1)) {x x0#1 y x1#1}))
      (Gen.pair Gen.int Gen.int)))
  
  (type (tree a)
    (| Leaf (Node (tree a) a (tree a)))
    (derive gen))
  
  (fn gen-tree ((gen-a#2 : (Gen.t a))) : (Gen.t (tree a))
    (Gen.sized
      (Gen.fix
        (lambda ((self#2 : (-> int (Gen.t (tree a)))) (n#2 : int))
          (if (<= n#2 0)
            (Gen.return Leaf)
            (Gen.oneof
              [(Gen.return Leaf)
               (Gen.map
                 (lambda ((p#2 : (tuple (tree a) (tuple a (tree a)))))
                   (let (((tuple x0#2 (tuple x1#2 x2#2)) p#2)) (Node x0#2 x1#2 x2#2)))
                 (Gen.pair (self#2 (Gen.half n#2)) (Gen.pair gen-a#2 (self#2 (Gen.half n#2)))))]))))))
  
  (type shape
    (| (Circle float) (Rect float float) (Poly (list (tuple int int))) Empty)
    (derive gen))
  
  (val gen-shape : (Gen.t shape)
    (Gen.oneof
      [(Gen.map (lambda ((x0#3 : float)) (Circle x0#3)) Gen.float)
       (Gen.map
         (lambda ((p#3 : (tuple float float))) (let (((tuple x0#3 x1#3) p#3)) (Rect x0#3 x1#3)))
         (Gen.pair Gen.float Gen.float))
       (Gen.map (lambda ((x0#3 : (list (tuple int int)))) (Poly x0#3))
         (Gen.list
           (Gen.map
             (lambda ((p#3 : (tuple int int))) (let (((tuple x0#3 x1#3) p#3)) (tuple x0#3 x1#3)))
             (Gen.pair Gen.int Gen.int))))
       (Gen.return Empty)]))
  
  (val trees : (Gen.t (tree int))
    (gen-tree Gen.small-int))
  $ nl emit --format text gen.nl
  type point = { x : int; y : int }
  
  let gen_point : point QCheck2.Gen.t =
    QCheck2.Gen.map
      (fun p__1 ->
        let x0__1, x1__1 = p__1 in
        { x = x0__1; y = x1__1 })
      (QCheck2.Gen.pair QCheck2.Gen.int QCheck2.Gen.int)
  
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  
  let gen_tree (gen_a__2 : 'a QCheck2.Gen.t) : 'a tree QCheck2.Gen.t =
    QCheck2.Gen.sized
      (QCheck2.Gen.fix (fun self__2 n__2 ->
           if n__2 <= 0 then QCheck2.Gen.return Leaf
           else
             Nl_rt.Gen.oneof
               (let t1 = QCheck2.Gen.return Leaf in
                let t2 =
                  QCheck2.Gen.map
                    (fun p__2 ->
                      let x0__2, (x1__2, x2__2) = p__2 in
                      Node (x0__2, x1__2, x2__2))
                    (let t3 = self__2 (Nl_rt.Gen.half n__2) in
                     let t4 =
                       QCheck2.Gen.pair gen_a__2 (self__2 (Nl_rt.Gen.half n__2))
                     in
                     QCheck2.Gen.pair t3 t4)
                in
                [ t1; t2 ])))
  
  type shape =
    | Circle of float
    | Rect of float * float
    | Poly of (int * int) list
    | Empty
  
  let gen_shape : shape QCheck2.Gen.t =
    Nl_rt.Gen.oneof
      (let t1 = QCheck2.Gen.map (fun x0__3 -> Circle x0__3) QCheck2.Gen.float in
       let t2 =
         QCheck2.Gen.map
           (fun p__3 ->
             let x0__3, x1__3 = p__3 in
             Rect (x0__3, x1__3))
           (QCheck2.Gen.pair QCheck2.Gen.float QCheck2.Gen.float)
       in
       let t3 =
         QCheck2.Gen.map
           (fun x0__3 -> Poly x0__3)
           (Nl_rt.Gen.list
              (QCheck2.Gen.map
                 (fun p__3 ->
                   let x0__3, x1__3 = p__3 in
                   (x0__3, x1__3))
                 (QCheck2.Gen.pair QCheck2.Gen.int QCheck2.Gen.int)))
       in
       let t4 = QCheck2.Gen.return Empty in
       [ t1; t2; t3; t4 ])
  
  let trees : int tree QCheck2.Gen.t = gen_tree QCheck2.Gen.nat_small
