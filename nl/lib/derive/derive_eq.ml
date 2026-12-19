(* The eq, compare and hash derivers (08 §3.2): equal-T, compare-T, hash-fold-T and hash-T.
   They share one structural walk (Derive_util.walk_ty) and differ in what a builtin type
   stands for and in how the components of a record or constructor are combined. *)

open Derive_util

let idx i = int_lit i
let prim_heads = [ "int"; "float"; "string"; "char"; "bool" ]
let cap = function "int" -> "Int" | "float" -> "Float" | "string" -> "String" | "char" -> "Char" | _ -> "Bool"

(* ---- shared pieces ---- *)

let param_args ~prefix ~mark ~ty ti =
  List.map (fun a -> ann (marked mark (param_fn ~prefix a)) (ty (atom a))) ti.params

let param_names ~prefix ~mark ti = List.map (fun a -> marked mark (param_fn ~prefix a)) ti.params

(* (match v ((C _ _) 0) ..): the declaration index of v's constructor *)
let index_of cs v =
  form "match" (v :: List.mapi (fun i c -> list [ ctor_pat c (List.map (fun _ -> wild) c.cargs); idx i ]) cs)


(* ---- eq and compare: one walker over a pair of values ---- *)

let and_all _ = function [] -> bool_lit true | [ e ] -> e | es -> form "and" es

(* first nonzero component: (let ((c e1)) (if (<> c 0) c REST)) *)
let lex mark = function
  | [] -> idx 0
  | es ->
      let c = marked mark "c" in
      let rec go = function
        | [] -> assert false
        | [ e ] -> e
        | e :: rest -> form "let" [ list [ list [ c; e ] ]; form "if" [ form "<>" [ c; idx 0 ]; c; go rest ] ]
      in
      go es

(* What differs between equal-T and compare-T: the function-name stem (also the prelude
   members Int.equal, List.compare, ..), the result type, the value of a unit, how component
   results combine, and the result for differing constructors. *)
type pair_spec = {
  stem : string;  (* "equal" | "compare" *)
  ret : string;
  unit_val : Sexp.t;
  combine : int -> Sexp.t list -> Sexp.t;  (* given the definition's mark *)
  other : ctor list -> Sexp.t -> Sexp.t -> Sexp.t;  (* the result for differing constructors *)
}

let eq_spec =
  { stem = "equal"; ret = "bool"; unit_val = bool_lit true; combine = and_all; other = (fun _ _ _ -> bool_lit false) }

let cmp_spec =
  { stem = "compare"; ret = "int"; unit_val = idx 0; combine = lex;
    other = (fun cs a b -> form "Int.compare" [ index_of cs a; index_of cs b ]) }

let pair_of_ty sp ~mark ~params ty =
  let params = List.map (fun a -> (a, marked mark (param_fn ~prefix:sp.stem a))) params in
  let p = marked mark "p" and q = marked mark "q" in
  let lam2 t body = form "lambda" [ list [ ann p t; ann q t ]; body ] in
  let containers = List.map (fun m -> m ^ "." ^ sp.stem) [ "List"; "Option"; "Result" ] in
  let special recur head args =
    (* the element comparer; a nested container comparer becomes (lambda (p q) (C p q)) *)
    let elem t = let c = recur t in if partial_iter containers c then lam2 t (apply c [ p; q ]) else c in
    match (head, args) with
    | h, [] when List.mem h prim_heads -> Some (atom (cap h ^ "." ^ sp.stem))
    | "unit", [] -> Some (lam2 (atom "unit") sp.unit_val)
    | ("list" | "option"), [ t ] -> Some (form (String.capitalize_ascii head ^ "." ^ sp.stem) [ elem t ])
    | "result", [ t; e ] -> Some (form ("Result." ^ sp.stem) [ elem t; elem e ])
    | "array", [ t ] ->
        let to_list x = form "Array.to_list" [ x ] in
        Some (lam2 (form "array" [ t ]) (form ("List." ^ sp.stem) [ elem t; to_list p; to_list q ]))
    | "tuple", (_ :: _ as ts) ->
        let n = List.length ts in
        let ys = mkvars mark "y" n and zs = mkvars mark "z" n in
        let body = sp.combine mark (List.map2 (fun t (y, z) -> apply (recur t) [ y; z ]) ts (List.combine ys zs)) in
        Some
          (lam2 (form "tuple" ts)
             (form "let" [ list [ list [ form "tuple" ys; p ] ]; form "let" [ list [ list [ form "tuple" zs; q ] ]; body ] ]))
    | _ -> None
  in
  walk_ty ~kind:sp.stem ~params ~special ty

(* A record folds its live fields with [combine]; a variant matches (tuple a b) per
   constructor, with a fallback arm when there are two or more constructors. *)
let pair_def sp ~mark ti =
  let a = marked mark "a" and b = marked mark "b" in
  let of_ty = pair_of_ty sp ~mark ~params:ti.params in
  let body =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ ->
        sp.combine mark
          (List.map (fun f -> apply (of_ty f.fty) [ form "." [ a; atom f.fname ]; form "." [ b; atom f.fname ] ]) (live fs))
    | [], (_ :: _ as cs), _ ->
        let arms =
          List.map
            (fun c ->
              let n = List.length c.cargs in
              let xs = mkvars mark "x" n and ys = mkvars mark "y" n in
              list
                [ form "tuple" [ ctor_pat c xs; ctor_pat c ys ];
                  sp.combine mark (List.map2 (fun t (x, y) -> apply (of_ty t) [ x; y ]) c.cargs (List.combine xs ys)) ])
            cs
        in
        let fallback = if List.length cs >= 2 then [ list [ wild; sp.other cs a b ] ] else [] in
        form "match" (form "tuple" [ a; b ] :: (arms @ fallback))
    | _, _, Some t -> apply (of_ty t) [ a; b ]
    | _ -> sp.combine mark []
  in
  form "fn"
    [ atom (fn_name sp.stem ti.name);
      list (param_args ~prefix:sp.stem ~mark ~ty:(fun t -> arrow [ t; t ] (atom sp.ret)) ti
            @ [ ann a (self_ty ti); ann b (self_ty ti) ]);
      atom ":"; atom sp.ret; body ]

(* ---- hash ---- *)

let hash_of_ty ~mark ~params ty =
  let params = List.map (fun a -> (a, marked mark (param_fn ~prefix:"hash-fold" a))) params in
  let s = marked mark "s" and p = marked mark "p" and l = marked mark "l" in
  let lam2 t body = form "lambda" [ list [ ann s (atom "int"); ann p t ]; body ] in
  let tag n = form "Hash.fold-int" [ s; idx n ] in
  let special recur head args =
    match (head, args) with
    | h, [] when List.mem h prim_heads -> Some (atom ("Hash.fold-" ^ h))
    | "unit", [] -> Some (atom "Hash.fold-unit")
    | "list", [ t ] ->
        Some (form "lambda" [ list [ ann s (atom "int"); ann l (form "list" [ t ]) ]; form "List.fold_left" [ recur t; s; l ] ])
    | "array", [ t ] ->
        Some
          (form "lambda"
             [ list [ ann s (atom "int"); ann l (form "array" [ t ]) ];
               form "List.fold_left" [ recur t; s; form "Array.to_list" [ l ] ] ])
    | "option", [ t ] ->
        let x = marked mark "x" in
        Some
          (lam2 (form "option" [ t ])
             (form "match" [ p; list [ atom "None"; tag 0 ]; list [ list [ atom "Some"; x ]; apply (recur t) [ tag 1; x ] ] ]))
    | "result", [ t; e ] ->
        let x = marked mark "x" in
        Some
          (lam2 (form "result" [ t; e ])
             (form "match"
                [ p; list [ list [ atom "Ok"; x ]; apply (recur t) [ tag 0; x ] ];
                  list [ list [ atom "Error"; x ]; apply (recur e) [ tag 1; x ] ] ]))
    | "tuple", (_ :: _ as ts) ->
        let ys = mkvars mark "y" (List.length ts) in
        let folded = List.fold_left2 (fun acc t y -> apply (recur t) [ acc; y ]) s ts ys in
        Some (lam2 (form "tuple" ts) (form "let" [ list [ list [ form "tuple" ys; p ] ]; folded ]))
    | _ -> None
  in
  walk_ty ~kind:"hash-fold" ~params ~special ty

let fold_def ~mark ti =
  let st = marked mark "st" and v = marked mark "v" in
  let of_ty = hash_of_ty ~mark ~params:ti.params in
  let fold acc pairs = List.fold_left (fun acc (hf, x) -> apply hf [ acc; x ]) acc pairs in
  let body =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ -> fold st (List.map (fun f -> (of_ty f.fty, form "." [ v; atom f.fname ])) (live fs))
    | [], (_ :: _ as cs), _ ->
        form "match"
          (v
          :: List.mapi
               (fun i c ->
                 let xs = mkvars mark "x" (List.length c.cargs) in
                 list
                   [ ctor_pat c xs;
                     fold (form "Hash.fold-int" [ st; idx i ]) (List.map2 (fun t x -> (of_ty t, x)) c.cargs xs) ])
               cs)
    | _, _, Some t -> apply (of_ty t) [ st; v ]
    | _ -> st
  in
  form "fn"
    [ atom (fn_name "hash-fold" ti.name);
      list (param_args ~prefix:"hash-fold" ~mark ~ty:(fun t -> arrow [ atom "int"; t ] (atom "int")) ti
            @ [ ann st (atom "int"); ann v (self_ty ti) ]);
      atom ":"; atom "int"; body ]

let hash_def ~mark ti =
  let v = marked mark "v" in
  let pfs = param_names ~prefix:"hash-fold" ~mark ti in
  form "fn"
    [ atom (fn_name "hash" ti.name);
      list (param_args ~prefix:"hash-fold" ~mark ~ty:(fun t -> arrow [ atom "int"; t ] (atom "int")) ti
            @ [ ann v (self_ty ti) ]);
      atom ":"; atom "int";
      form "Hash.finish" [ apply (atom (fn_name "hash-fold" ti.name)) (pfs @ [ atom "Hash.init"; v ]) ] ]

(* ---- the impls ---- *)

type defs = ((string * int * Sexp.t) list, Diag.t list) result

let generate_eq ~fresh_mark (_ : tyinfo list) ti : defs =
  match check_no_rows ~deriver:"eq" [ ti ] with
  | _ :: _ as ds -> Error ds
  | [] -> let m = fresh_mark () in Ok [ (fn_name "equal" ti.name, m, pair_def eq_spec ~mark:m ti) ]

let generate_compare ~fresh_mark (_ : tyinfo list) ti : defs =
  match check_no_rows ~deriver:"compare" [ ti ] with
  | _ :: _ as ds -> Error ds
  | [] -> let m = fresh_mark () in Ok [ (fn_name "compare" ti.name, m, pair_def cmp_spec ~mark:m ti) ]

let generate_hash ~fresh_mark (_ : tyinfo list) ti : defs =
  match check_no_rows ~deriver:"hash" [ ti ] with
  | _ :: _ as ds -> Error ds
  | [] ->
      let m1 = fresh_mark () in
      let fold = fold_def ~mark:m1 ti in
      let m2 = fresh_mark () in
      Ok [ (fn_name "hash-fold" ti.name, m1, fold); (fn_name "hash" ti.name, m2, hash_def ~mark:m2 ti) ]

let self ~name ~params = if params = [] then atom name else list (atom name :: List.map atom params)

let sig_val ~name ~params ~kind ~pf ~tail =
  let s = self ~name ~params in
  form "val" [ atom (fn_name kind name); atom ":"; arrow (List.map (fun a -> pf (atom a)) params @ tail s) (atom (if kind = "equal" then "bool" else "int")) ]

let sig_eq ~name ~params =
  [ sig_val ~name ~params ~kind:"equal" ~pf:(fun a -> arrow [ a; a ] (atom "bool")) ~tail:(fun s -> [ s; s ]) ]

let sig_compare ~name ~params =
  [ sig_val ~name ~params ~kind:"compare" ~pf:(fun a -> arrow [ a; a ] (atom "int")) ~tail:(fun s -> [ s; s ]) ]

let sig_hash ~name ~params =
  let pf a = arrow [ atom "int"; a ] (atom "int") in
  [ sig_val ~name ~params ~kind:"hash-fold" ~pf ~tail:(fun s -> [ atom "int"; s ]);
    sig_val ~name ~params ~kind:"hash" ~pf ~tail:(fun s -> [ s ]) ]
