(* The show deriver (08 §3.2, §3.3): pp-T (a Format printer) and show-T (a string), over the
   Format prelude module, whose runtime printers (Nl_rt.Pp) pin the text format. *)

open Derive_util

let fmt_ty = atom "Format.formatter"

(* (-> Format.formatter a unit) *)
let printer_ty a = form "->" [ fmt_ty; a; atom "unit" ]

let prims =
  [ ("int", "Format.pp-int"); ("float", "Format.pp-float"); ("string", "Format.pp-string");
    ("char", "Format.pp-char"); ("bool", "Format.pp-bool"); ("unit", "Format.pp-unit") ]

(* (P f x): a printer applied, flattening an application (pp-tree pp-a) into (pp-tree pp-a f x). *)
let app_printer (pr : Sexp.t) f x =
  match pr.node with
  | List (Paren, h :: args) when Sexp.ident_name h <> Some "lambda" -> list ((h :: args) @ [ f; x ])
  | _ -> list [ pr; f; x ]

(* [pp_of_ty ~mark tis ~params ty]: an expression of type (-> Format.formatter ty unit). Type
   parameter [a] stands for the marked argument pp-a; locals introduced here carry [mark]. *)
let pp_of_ty ~mark (_ : tyinfo list) ~params ty =
  let params = List.map (fun a -> (a, marked mark (param_fn ~prefix:"pp" a))) params in
  let f = marked mark "f" and g = marked mark "g" and p = marked mark "p" in
  let containers = [ "Format.pp-list"; "Format.pp-array"; "Format.pp-option"; "Format.pp-result" ] in
  let special recur head args =
    (* the element printer; a nested container printer becomes (lambda (f e) (P f e)) *)
    let elem t =
      let pr = recur t in
      if partial_iter containers pr then
        let e = marked mark "e" in
        form "lambda" [ list [ list [ f; atom ":"; fmt_ty ]; list [ e; atom ":"; t ] ]; app_printer pr f e ]
      else pr
    in
    match (head, args) with
    | _, [] when List.mem_assoc head prims -> Some (atom (List.assoc head prims))
    | "list", [ t ] -> Some (form "Format.pp-list" [ elem t ])
    | "array", [ t ] -> Some (form "Format.pp-array" [ elem t ])
    | "option", [ t ] -> Some (form "Format.pp-option" [ elem t ])
    | "result", [ t; e ] -> Some (form "Format.pp-result" [ elem t; elem e ])
    | "|", _ -> Some (atom "Format.pp-opaque")  (* an error row *)
    | "tuple", (_ :: _ as ts) ->
        let ys = List.mapi (fun i _ -> marked mark ("y" ^ string_of_int i)) ts in
        let tuple_ty = form "tuple" ts in
        Some
          (form "lambda"
             [ list [ list [ f; atom ":"; fmt_ty ]; list [ p; atom ":"; tuple_ty ] ];
               form "let"
                 [ list [ list [ form "tuple" ys; p ] ];
                   form "Format.pp-tuple"
                     [ f;
                       sq
                         (List.map2
                            (fun t y -> form "lambda" [ list [ list [ g; atom ":"; fmt_ty ] ]; app_printer (recur t) g y ])
                            ts ys) ] ] ])
    | _ -> None
  in
  walk_ty ~kind:"pp" ~params ~special ty

(* the printer of a field or constructor argument, as a thunk (lambda ((f : Format.formatter)) ..) *)
let thunk ~mark tis ~params ~opaque ty x =
  let f = marked mark "f" in
  let pr = if opaque then atom "Format.pp-opaque" else pp_of_ty ~mark tis ~params ty in
  form "lambda" [ list [ list [ f; atom ":"; fmt_ty ] ]; app_printer pr f x ]

let param_args ~mark ti =
  List.map (fun a -> list [ marked mark (param_fn ~prefix:"pp" a); atom ":"; printer_ty (atom a) ]) ti.params

let pp_def ~mark tis ti =
  let fmt = marked mark "fmt" and v = marked mark "v" in
  let params = ti.params in
  let body =
    match (ti.fields, ti.ctors, ti.alias) with
    | (_ :: _ as fs), _, _ ->
        form "Format.pp-record"
          [ fmt;
            sq
              (List.map
                 (fun fl ->
                   form "tuple"
                     [ str fl.fname;
                       thunk ~mark tis ~params ~opaque:fl.opaque fl.fty (form "." [ v; atom fl.fname ]) ])
                 fs) ]
    | [], (_ :: _ as cs), _ ->
        form "match"
          (v
          :: List.map
               (fun c ->
                 let xs = List.mapi (fun i _ -> marked mark ("x" ^ string_of_int i)) c.cargs in
                 let pat = if xs = [] then atom c.cname else list (atom c.cname :: xs) in
                 list
                   [ pat;
                     form "Format.pp-ctor"
                       [ fmt; str c.cname;
                         sq (List.map2 (fun t x -> thunk ~mark tis ~params ~opaque:false t x) c.cargs xs) ] ])
               cs)
    | _, _, Some t -> app_printer (pp_of_ty ~mark tis ~params t) fmt v
    | _ -> form "Format.pp-opaque" [ fmt; v ]
  in
  form "fn"
    [ atom (fn_name "pp" ti.name);
      list (param_args ~mark ti @ [ list [ fmt; atom ":"; fmt_ty ]; list [ v; atom ":"; self_ty ti ] ]);
      atom ":"; atom "unit"; body ]

let show_def ~mark ti =
  let v = marked mark "v" in
  let pp = app (atom (fn_name "pp" ti.name)) (List.map (fun a -> marked mark (param_fn ~prefix:"pp" a)) ti.params) in
  form "fn"
    [ atom (fn_name "show" ti.name);
      list (param_args ~mark ti @ [ list [ v; atom ":"; self_ty ti ] ]);
      atom ":"; atom "string"; form "Format.to-string" [ pp; v ] ]

(* (name, mark, form) per definition, pp-T then show-T *)
let generate ~fresh_mark (tis : tyinfo list) (ti : tyinfo) : ((string * int * Sexp.t) list, Diag.t list) result =
  match check_supported ~deriver:"show" [ ti ] with
  | _ :: _ as ds -> Error ds
  | [] ->
      let m1 = fresh_mark () in
      let pp = pp_def ~mark:m1 tis ti in
      let m2 = fresh_mark () in
      Ok [ (fn_name "pp" ti.name, m1, pp); (fn_name "show" ti.name, m2, show_def ~mark:m2 ti) ]

(* sig items for (type tyhead (derive show)) (08 §3.4) *)
let sig_vals ~name ~params =
  let self = if params = [] then atom name else list (atom name :: List.map atom params) in
  let pfs = List.map (fun a -> printer_ty (atom a)) params in
  [ form "val" [ atom (fn_name "pp" name); atom ":"; form "->" (pfs @ [ fmt_ty; self; atom "unit" ]) ];
    form "val" [ atom (fn_name "show" name); atom ":"; form "->" (pfs @ [ self; atom "string" ]) ] ]
