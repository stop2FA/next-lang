(* The gen deriver (08 §3.2): gen-T, a QCheck2-backed generator (Gen.t T) with integrated
   shrinking. Products are generated as right-nested Gen.pair and mapped to the constructor
   or record; a recursive variant is generated with Gen.sized/Gen.fix, where a recursive
   occurrence is (self (Gen.half n)) and size 0 only offers the constructors that do not
   mention the type. A list or array whose element mentions the type is (Gen.list-sized
   (lambda (m) elem) n): at most (min 4 n) elements, each built with fuel n/(k+1) for k
   elements, so the total size stays bounded by the fuel. *)

open Derive_util

let gen_ty a = form "Gen.t" [ a ]
let prims = [ "int"; "float"; "string"; "char"; "bool"; "unit" ]
let cap = String.capitalize_ascii

(* ---- products ---- *)

let rec nest f = function [] -> assert false | [ x ] -> x | x :: rest -> f x (nest f rest)

(* [mapped ~mark gens tys body]: a generator of [body xs], the generated components bound to
   xs: no component -> Gen.return; one -> Gen.map over a lambda; several -> right-nested
   Gen.pair destructured by a let. *)
let mapped ~mark (gens : Sexp.t list) (tys : Sexp.t list) (body : Sexp.t list -> Sexp.t) =
  let xs = mkvars mark "x" (List.length gens) in
  match (gens, tys) with
  | [], _ -> form "Gen.return" [ body [] ]
  | [ g ], [ t ] -> form "Gen.map" [ form "lambda" [ list [ ann (List.hd xs) t ]; body xs ]; g ]
  | _ ->
      let p = marked mark "p" in
      let tuple2 a b = form "tuple" [ a; b ] in
      let pty = nest tuple2 tys and pat = nest tuple2 xs in
      form "Gen.map"
        [ form "lambda" [ list [ ann p pty ]; form "let" [ list [ list [ pat; p ] ]; body xs ] ];
          nest (fun a b -> form "Gen.pair" [ a; b ]) gens ]

(* ---- element generators ---- *)

let rec mentions names (ty : Sexp.t) =
  match ty.node with
  | Atom (Ident, n) -> List.mem n names
  | List (_, l) -> List.exists (mentions names) l
  | _ -> false

(* [self_call]: the generator a recursive occurrence becomes; [fuel]: the size in scope *)
let rec gen_of_ty ~mark ~(me : string option) ~self ~fuel ~self_call ~params:params0 ty =
  let params = List.map (fun a -> (a, marked mark (param_fn ~prefix:"gen" a))) params0 in
  let x = marked mark "x" and e = marked mark "e" in
  (* a list of elements that mention the type: each element gets a share m of the fuel *)
  let shared t =
    let m = marked mark "m" in
    form "Gen.list-sized"
      [ form "lambda"
          [ list [ ann m (atom "int") ];
            gen_of_ty ~mark ~me ~self ~fuel:m ~self_call:(list [ self; m ]) ~params:params0 t ];
        fuel ]
  in
  let recursive_elem t = match me with Some n -> mentions [ n ] t | None -> false in
  let special recur head args =
    match (head, args) with
    | h, _ when Some h = me -> Some self_call
    | h, [] when List.mem h prims -> Some (atom ("Gen." ^ h))
    | "list", [ t ] when recursive_elem t -> Some (shared t)
    | "array", [ t ] when recursive_elem t -> Some (form "Gen.map" [ atom "Array.of_list"; shared t ])
    | "list", [ t ] -> Some (form "Gen.list" [ recur t ])
    | "option", [ t ] -> Some (form "Gen.option" [ recur t ])
    | "array", [ t ] -> Some (form "Gen.map" [ atom "Array.of_list"; form "Gen.list" [ recur t ] ])
    | "result", [ t; er ] ->
        Some
          (form "Gen.oneof"
             [ sq
                 [ form "Gen.map" [ form "lambda" [ list [ ann x t ]; form "Ok" [ x ] ]; recur t ];
                   form "Gen.map" [ form "lambda" [ list [ ann e er ]; form "Error" [ e ] ]; recur er ] ] ])
    | "tuple", [ t ] -> Some (recur t)
    | "tuple", (_ :: _ as ts) -> Some (mapped ~mark (List.map recur ts) ts (fun xs -> form "tuple" xs))
    | _ -> None
  in
  walk_ty ~kind:"gen" ~params ~special ty

(* ---- support checks ---- *)

let check ti =
  match check_no_rows ~deriver:"gen" [ ti ] with
  | _ :: _ as ds -> ds
  | [] -> (
      let unsup at reason =
        [ diag "expand/derive-unsupported" at ~fixes:[ hint ("write " ^ fn_name "gen" ti.name ^ " by hand") ]
            (Printf.sprintf "gen cannot derive for %s: %s; write %s by hand" ti.name reason (fn_name "gen" ti.name)) ]
      in
      let bad_opaque =
        List.filter_map
          (fun f ->
            if f.opaque && f.default = None then
              Some
                (if has_arrow f.fty then
                   diag "expand/derive-unsupported" f.fsx ~fixes:[ hint "add (default e)" ]
                     (Printf.sprintf "gen cannot derive for %s: function-typed field %s has no (default e); write %s by hand"
                        ti.name f.fname (fn_name "gen" ti.name))
                 else
                   diag "expand/derive-attr" f.fsx ~fixes:[ hint "add (default e), the value the generator supplies" ]
                     (Printf.sprintf "opaque field %s needs (default e)" f.fname))
            else None)
          ti.fields
      in
      if bad_opaque <> [] then bad_opaque
      else
        let others = List.filter (fun n -> n <> ti.name) ti.group in
        let live_tys =
          List.map (fun f -> f.fty) (live ti.fields) @ List.concat_map (fun c -> c.cargs) ti.ctors @ Option.to_list ti.alias
        in
        if List.exists (mentions others) live_tys then
          unsup ti.def "it refers to another type of its (and ..) group"
        else
          let recursive = List.exists (mentions [ ti.name ]) live_tys in
          if recursive && ti.ctors = [] then unsup ti.def "it is a recursive record or alias with no base constructor"
          else if recursive && List.for_all (fun c -> List.exists (mentions [ ti.name ]) c.cargs) ti.ctors then
            unsup ti.def "every constructor is recursive, so there is no base case"
          else if ti.fields = [] && ti.ctors = [] && ti.alias = None then unsup ti.def "it is an empty type"
          else [])

(* ---- the definition ---- *)

let oneof = function [ g ] -> g | gs -> form "Gen.oneof" [ sq gs ]

let gen_def ~mark ti =
  let recursive = List.exists (mentions [ ti.name ]) (List.map (fun f -> f.fty) (live ti.fields) @ List.concat_map (fun c -> c.cargs) ti.ctors @ Option.to_list ti.alias) in
  let self = marked mark "self" and n = marked mark "n" in
  let self_call = list [ self; form "Gen.half" [ n ] ] in
  let me = if recursive then Some ti.name else None in
  let of_ty = gen_of_ty ~mark ~me ~self ~fuel:n ~self_call ~params:ti.params in
  let ctor_gen c =
    mapped ~mark (List.map of_ty c.cargs) c.cargs (fun xs -> if xs = [] then atom c.cname else list (atom c.cname :: xs))
  in
  let record_gen fs =
    mapped ~mark
      (List.map (fun f -> match (f.opaque, f.default) with true, Some d -> form "Gen.return" [ d ] | _ -> of_ty f.fty) fs)
      (List.map (fun f -> f.fty) fs)
      (fun xs -> mk (List (Brace, List.concat (List.map2 (fun f x -> [ atom f.fname; x ]) fs xs))))
  in
  let full, base =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ -> let g = record_gen fs in (g, g)
    | [], (_ :: _ as cs), _ ->
        let non_rec = List.filter (fun c -> not (List.exists (mentions [ ti.name ]) c.cargs)) cs in
        (oneof (List.map ctor_gen cs), oneof (List.map ctor_gen non_rec))
    | _, _, Some t -> let g = of_ty t in (g, g)
    | _ -> assert false
  in
  let body =
    if not recursive then full
    else
      form "Gen.sized"
        [ form "Gen.fix"
            [ form "lambda"
                [ list [ ann self (arrow [ atom "int" ] (gen_ty (self_ty ti))); ann n (atom "int") ];
                  form "if" [ form "<=" [ n; int_lit 0 ]; base; full ] ] ] ]
  in
  let name = atom (fn_name "gen" ti.name) in
  if ti.params = [] then form "val" [ name; atom ":"; gen_ty (self_ty ti); body ]
  else
    form "fn"
      [ name;
        list (List.map (fun a -> ann (marked mark (param_fn ~prefix:"gen" a)) (gen_ty (atom a))) ti.params);
        atom ":"; gen_ty (self_ty ti); body ]

let generate ~fresh_mark (_ : tyinfo list) ti : ((string * int * Sexp.t) list, Diag.t list) result =
  match check ti with
  | _ :: _ as ds -> Error ds
  | [] ->
      let m = fresh_mark () in
      Ok [ (fn_name "gen" ti.name, m, gen_def ~mark:m ti) ]

let sig_vals ~name ~params =
  let self = if params = [] then atom name else list (atom name :: List.map atom params) in
  let t = gen_ty self in
  [ form "val" [ atom (fn_name "gen" name); atom ":"; (if params = [] then t else arrow (List.map (fun a -> gen_ty (atom a)) params) t) ] ]
