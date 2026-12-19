(* The prelude's library table. See lib_table.mli. *)

type lib = { nl : string; findlib : string; only : Target.t option }

let fail fmt = Printf.ksprintf (fun m -> failwith ("libraries.sexp: " ^ m)) fmt

let atom (x : Sexp.t) = match x.node with Sexp.Atom (_, s) -> Some s | List _ -> None

let entry i (x : Sexp.t) =
  match x.node with
  | Sexp.List (Paren, l) -> (
      match List.map atom l with
      | [ Some nl; Some findlib ] -> { nl; findlib; only = None }
      | [ Some nl; Some findlib; Some t ] -> (
          match Target.of_string t with Some t -> { nl; findlib; only = Some t } | None -> fail "entry %d: target `%s` is not ocaml or melange" i t)
      | _ -> fail "entry %d is not a list of 2 or 3 atoms" i)
  | _ -> fail "entry %d is not a parenthesised list" i

let parse src =
  let r = Reader.read_string ~file:"libraries.sexp" src in
  (match r.diags with d :: _ -> fail "%s" d.Diag.message | [] -> ());
  match r.tops with
  | [ { form = { node = List (Paren, es); _ }; _ } ] -> List.mapi entry es
  | _ -> fail "expected one list of entries"

let table = lazy (parse Prelude_libraries.src)

let find n = List.find_opt (fun l -> l.nl = n) (Lazy.force table)
