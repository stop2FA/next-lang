(* The refined interop items and the boundaries checked at runtime (06 §8, 11 §6): see boundary.mli. *)

type t = { params : (string option * Ast.ty) list; ret : Ast.ty; optional : bool list; bmp : string list }

(* the Decimal vals are trusted contracts: every one names an alias or a refinement *)
let decimal =
  List.map (fun n -> "Decimal." ^ n)
    [ "parse-cents?"; "parse-pnl?"; "parse-ticks?"; "parse-micros?"; "parse-bp?"; "to-string-cents"; "to-string-pnl";
      "to-string-ticks"; "to-string-micros"; "to-string-bp"; "format"; "div-floor"; "div-ceil"; "mul-div-floor"; "mul-bp";
      "mul-bp-ticks"; "notional"; "pnl-of-cents"; "cents-of-pnl?" ]
  @ List.concat_map (fun a -> [ "Decimal." ^ a ^ "-of-yojson"; "Decimal." ^ a ^ "-of-sexp" ]) [ "cents"; "pnl"; "ticks"; "micros"; "bp" ]

let checked = [ "Array.get!"; "Array.set!" ] @ decimal

let refined (f : Tast.file) = Env.refined_prelude () @ f.nli_refined

(* a labelled argument [(~x : T)] or [(?x : T)] names [x] (Ast.arg_name); an optional's argument is
   an option and its refinement is on the payload *)
let arrow (r : Env.refined) =
  match r.rty with
  | Ast.TArrow (params, ret) ->
      Some
        ( r.rml,
          { params = List.map (fun (n, t) -> (Ast.arg_name n, t)) params; ret;
            optional = List.map (fun (n, _) -> match Ast.lbl_of_name n with Optional _ -> true | _ -> false) params;
            bmp = r.rmp } )
  | _ -> None

let prelude_checks = lazy (List.filter_map (fun (r : Env.refined) -> if List.mem r.rname checked then arrow r else None) (Env.refined_prelude ()))

let checks (f : Tast.file) = Lazy.force prelude_checks @ List.filter_map arrow f.nli_refined

let lookup (bs : (string * t) list) (callee : string) : t option = List.assoc_opt callee bs
