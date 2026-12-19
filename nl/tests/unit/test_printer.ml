(* Counterexample printers. *)

let ty s = Nl.Ty.(TCon ({ modpath = []; name = s }, []))

let prop_printers ~derive =
  let src = Printf.sprintf "(type pt (record (x : int)) (derive %s gen))\n(property \"p\" ((v (Gen.list gen-pt))) (= v v))" derive in
  let f = Testlib.tast_file ~name:"printer" src in
  List.find_map (function Nl.Tast.TProperty { printers; _ } -> Some printers | _ -> None) f.Nl.Tast.tops

let init () =
  Run.register "printer: builtins and composites" (fun () ->
    let env = Nl.Env.empty_module ~parent:None [] in
    let open Nl.Ty in
    let t = app1 "list" (TTuple [ int_; string_ ]) in
    Run.eq (Nl.Printer.of_ty env t) (Nl.Printer.List (Nl.Printer.Tuple [ Nl.Printer.Int; Nl.Printer.String ]));
    Run.eq (Nl.Printer.of_ty env (app1 "array" int_)) (Nl.Printer.Opaque "(array int)");
    Run.eq (Nl.Printer.has_opaque (Nl.Printer.of_ty env (TArrow (Nolabel, int_, int_)))) true;
    Run.eq (Nl.Printer.of_ty env (TCon ({ modpath = [ "Sexp" ]; name = "t" }, []))) Nl.Printer.Identity;
    ignore ty);
  Run.register "printer: labelled arrows (Ty.to_string)" (fun () ->
    let open Nl.Ty in
    Run.eq ~show:Fun.id
      (to_string (larrows [ (Labelled "x", int_); (Optional "y", string_); (Nolabel, unit_) ] int_))
      "(-> (~x : int) (?y : string) unit int)";
    Run.eq ~show:Fun.id (to_string (arrows [ int_; string_ ] bool_)) "(-> int string bool)");
  Run.register "printer: user type with T-to-sexp, show-T, neither" (fun () ->
    let open Nl.Printer in
    Run.eq (prop_printers ~derive:"sexp") (Some [ List (Sexp ([], "pt", [])) ]);
    Run.eq (prop_printers ~derive:"show") (Some [ List (Show ([], "pt", [])) ]);
    match prop_printers ~derive:"" with Some [ List (Opaque _) ] -> () | _ -> failwith "neither")

(* the printers of the first property of [src] *)
let printers_of src =
  let f = Testlib.tast_file ~name:"printer" src in
  List.find_map (function Nl.Tast.TProperty { printers; _ } -> Some printers | _ -> None) f.Nl.Tast.tops

let diag_codes src = Testlib.codes src

(* a candidate printer is accepted only when its type fits *)
let () =
  Run.register "printer: a wrongly typed hand-written show-T or T-to-sexp is not a printer" (fun () ->
    let open Nl.Printer in
    let wrong_show = "(type pt (record (x : int)) (derive gen))\n(fn show-pt ((p : pt) (verbose : bool)) : string \"pt\")\n(property \"p\" ((v gen-pt)) true)" in
    (match printers_of wrong_show with Some [ Opaque "pt" ] -> () | _ -> failwith "show-pt of the wrong type was chosen");
    Run.contains (String.concat "," (diag_codes wrong_show)) "test/no-printer";
    let wrong_sexp = "(type pt (record (x : int)) (derive gen show))\n(fn pt-to-sexp ((p : pt)) : string \"nope\")\n(property \"p\" ((v gen-pt)) true)" in
    Run.eq (printers_of wrong_sexp) (Some [ Show ([], "pt", []) ]);
    let right = "(type pt (record (x : int)) (derive gen))\n(fn show-pt ((p : pt)) : string \"pt\")\n(property \"p\" ((v gen-pt)) true)" in
    Run.eq (printers_of right) (Some [ Show ([], "pt", []) ]);
    (* a parametric show-T must take one Format printer per parameter *)
    let wrong_param = "(type (box a) (| (Box a)) (derive gen))\n(fn show-box ((f : (-> a string)) (b : (box a))) : string \"b\")\n(property \"p\" ((v (gen-box Gen.int))) true)" in
    (match printers_of wrong_param with Some [ Opaque _ ] -> () | _ -> failwith "show-box of the wrong type was chosen"))

(* nested printers *)
let () =
  Run.register "printer: nested user printers and their emitted text" (fun () ->
    let open Nl.Printer in
    let decls = "(type point (record (x : int) (y : int)) (derive gen sexp show))\n(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show gen))\n" in
    let ps = printers_of (decls ^ "(property \"p\" ((a (Gen.list (Gen.option gen-point))) (b (Gen.pair gen-point (gen-tree gen-point)))) true)") in
    Run.eq ps (Some [ List (Option (Sexp ([], "point", []))); Tuple [ Sexp ([], "point", []); Show ([], "tree", [ Sexp ([], "point", []) ]) ] ]);
    let ec = Nl.Emit.empty_ctx in
    Run.eq ~show:(fun s -> s) (Nl.Emit.printer_text ~ec (List (Option (Sexp ([], "point", [])))))
      "(Nl_rt.Sexp_of.list (Nl_rt.Sexp_of.option (point_to_sexp)))";
    Run.eq ~show:(fun s -> s)
      (Nl.Emit.printer_text ~ec (Tuple [ Sexp ([], "point", []); Show ([], "tree", [ Sexp ([], "point", []) ]) ]))
      "(fun (y0, y1) -> Nl_rt.Sexp_of.tuple [ (point_to_sexp) y0; (Nl_rt.Sexp_of.of_show (show_tree (Nl_rt.Pp.of_sexp (point_to_sexp)))) y1 ])";
    (* a show-only element type nests as its Format printer *)
    Run.eq ~show:(fun s -> s) (Nl.Emit.printer_text ~ec (Show ([], "tree", [ Show ([], "point", []) ])))
      "(Nl_rt.Sexp_of.of_show (show_tree pp_point))")
