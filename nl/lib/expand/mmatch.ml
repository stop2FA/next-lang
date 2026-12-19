open Macro

type binding = One of Sexp.t | Many of binding list
type env = (string * binding) list
type mismatch = { arg_index : int; expected : string; found : Sexp.t option }

let expr_excluded =
  [ "fn"; "val"; "type"; "module"; "functor"; "sig"; "open"; "require"; "import"; "defmacro"; "splice";
    "test"; "test-io"; "property"; "example"; "measure"; "qualifier"; "pred"; "lemma" ]

let fragment_ok (f : frag) (s : Sexp.t) =
  match (f, s.node) with
  | Ident, Atom (Ident, _) -> true
  | Ident, _ -> false
  | Expr, List (Paren, h :: _) -> (
      match Sexp.ident_name h with Some n -> not (List.mem n expr_excluded) | None -> true)
  | Expr, _ -> true
  | Type, Atom (Ident, _) | Type, List ((Paren | Brace), _) -> true
  | Type, _ -> false
  | Pat, _ -> true
  | Block, List (Paren, h :: _) -> Sexp.ident_name h = Some "do"
  | Block, _ -> false

let frag_name = function
  | Ident -> ":ident" | Expr -> ":expr" | Type -> ":type" | Pat -> ":pat" | Block -> ":block"

let bracket_name = function
  | Sexp.Paren -> "(...) list" | Square -> "[...] list" | Brace -> "{...} list"

let rec pat_names = function
  | PVar (x, _) -> [ x ]
  | PWild | PLit _ | PAtom _ -> []
  | PList (_, es) -> List.concat_map (function Single p | Ellipsis p -> pat_names p) es

let expected_of = function
  | PVar (_, Some f) -> frag_name f
  | PVar (_, None) | PWild -> "any form"
  | PLit l -> "`" ^ l ^ "`"
  | PAtom (_, s) -> "`" ^ s ^ "`"
  | PList (br, _) -> bracket_name br

let plural n = if n = 1 then "1 argument" else Printf.sprintf "%d arguments" n

let ( let* ) = Result.bind

let match_clause ~literals:_ ~same_binding pat (sx : Sexp.t) : (env, mismatch) result =
  let fail ?(i = 0) expected found = Error { arg_index = i; expected; found } in
  let rec mp ~top p (s : Sexp.t) : (env, mismatch) result =
    match (p, s.node) with
    | PWild, _ -> Ok []
    | PVar (x, None), _ -> Ok [ (x, One s) ]
    | PVar (x, Some f), _ ->
        if fragment_ok f s then Ok [ (x, One s) ] else fail (frag_name f) (Some s)
    | PLit l, Atom (Ident, l') when l = l' && same_binding l s -> Ok []
    | PAtom (k, a), Atom (k', a') when k = k' && a = a' -> Ok []
    | (PLit _ | PAtom _), _ -> fail (expected_of p) (Some s)
    | PList (br, es), List (br', xs) when br = br' -> ml ~top es xs
    | PList _, _ -> fail (expected_of p) (Some s)
  and ml ~top es xs =
    let child i p x =
      match mp ~top:false p x with
      | Ok e -> Ok e
      | Error m -> Error (if top then { m with arg_index = i } else m)
    in
    let rec seq i ps xs acc =
      match (ps, xs) with
      | [], [] -> Ok (List.concat (List.rev acc), i)
      | p :: ps, x :: xs -> (
          match child i p x with Ok e -> seq (i + 1) ps xs (e :: acc) | Error m -> Error m)
      | _ -> assert false
    in
    let is_ell = function Ellipsis _ -> true | Single _ -> false in
    match List.find_opt is_ell es with
    | None ->
        let np = List.length es and nx = List.length xs in
        if np <> nx then fail (plural (np - 1)) (if nx > np then Some (List.nth xs np) else None)
        else
          Result.map fst
            (seq 0 (List.map (function Single p | Ellipsis p -> p) es) xs [])
    | Some _ ->
        let rec split pre = function
          | Ellipsis p :: post -> (List.rev pre, p, post)
          | Single p :: r -> split (p :: pre) r
          | [] -> assert false
        in
        let pre, mid, post =
          let pre, mid, post = split [] es in
          (pre, mid, List.map (function Single p | Ellipsis p -> p) post)
        in
        let npre = List.length pre and npost = List.length post and nx = List.length xs in
        if nx < npre + npost then
          fail ("at least " ^ plural (npre + npost - 1)) None
        else
          let nmid = nx - npre - npost in
          let take n l = List.filteri (fun i _ -> i < n) l and drop n l = List.filteri (fun i _ -> i >= n) l in
          let* (e1, _) = seq 0 pre (take npre xs) [] in
          let mids = take nmid (drop npre xs) in
          let* envs =
            let rec go i acc = function
              | [] -> Ok (List.rev acc)
              | x :: r -> (
                  match child (npre + i) mid x with Ok e -> go (i + 1) (e :: acc) r | Error m -> Error m)
            in
            go 0 [] mids
          in
          let e_mid =
            List.map
              (fun v -> (v, Many (List.map (fun e -> List.assoc v e) envs)))
              (pat_names mid)
          in
          let* (e3, _) = seq (npre + nmid) post (drop (npre + nmid) xs) [] in
          Ok (e1 @ e_mid @ e3)
  in
  mp ~top:true pat sx

(* ---- instantiation ---- *)

let is_ell (s : Sexp.t) = match s.node with Atom (Ident, "...") -> true | _ -> false

(* a call pun [~x] / [?x]: its variable [x] *)
let pun_var x = match Core_parse.label_of_token x with Some ((ALabelled l | AOptional l), `Pun) -> Some l | _ -> None

let rec idents (s : Sexp.t) =
  match s.node with
  | Atom (Ident, x) -> x :: Option.to_list (pun_var x)
  | Atom _ -> []
  | List (Paren, [ a; b ]) when is_ell a && is_ell b -> []
  | List (_, l) -> List.concat_map idents l

let instantiate (env : env) ~mark (tmpl : Sexp.t) : Sexp.t =
  let rec inst env (t : Sexp.t) : Sexp.t =
    match t.node with
    | Atom (Ident, x) -> (
        match List.assoc_opt x env with
        | Some (One s) -> s
        | Some (Many _) ->
            invalid_arg (Printf.sprintf "pattern variable `%s` repeats but is used without `...`" x)
        | None -> if x = "..." then t else { t with mark = Some mark })
    | Atom _ -> t
    | List (br, l) -> { t with node = List (br, kids env l) }
  (* a list's elements: a parameter list (of fn, lemma, lambda, a letrec binding) is instantiated
     without pun rewriting, so [~x] there stays a labelled parameter *)
  and kids env l =
    let head = match l with h :: _ -> Sexp.ident_name h | [] -> None in
    let params_at = match head with Some ("fn" | "lemma") -> [ 2 ] | Some "lambda" -> [ 1 ] | _ -> [] in
    match (head, l) with
    | Some "letrec", h :: ({ node = List (bbr, bl); _ } as bs) :: rest ->
        elems env [ h ] @ ({ bs with node = List (bbr, elems ~leaf:binding_of env bl) } :: elems env rest)
    | _ -> (
        match params_at with
        | [ i ] when List.length l > i && not (match List.nth_opt l (i + 1) with Some d -> is_ell d | None -> false) ->
            elems env (List.filteri (fun j _ -> j < i) l) @ [ params env (List.nth l i) ] @ elems env (List.filteri (fun j _ -> j > i) l)
        | _ -> elems env l)
  and params env (ps : Sexp.t) =
    match ps.node with
    | List (br, l) -> { ps with node = List (br, elems ~puns:false env l) }
    | Atom _ -> inst env ps
  and binding_of env (b : Sexp.t) =
    match b.node with
    | List (br, nm :: ps :: body) -> { b with node = List (br, elems env [ nm ] @ [ params env ps ] @ elems env body) }
    | _ -> inst env b
  and elems ?(puns = true) ?(leaf = inst) env = function
    | [] -> []
    | ({ Sexp.node = Atom (Ident, x); _ } as a) :: rest
      when puns && (match pun_var x with Some v -> (match List.assoc_opt v env with Some (One _) -> true | _ -> false) | None -> false) ->
        (* a call pun [~x] of a pattern variable [x] is [~x:] and the
           argument [x] stands for *)
        let v = Option.get (pun_var x) in
        let lbl = { a with node = Atom (Ident, String.sub x 0 1 ^ v ^ ":"); mark = Some mark } in
        lbl :: inst env { a with node = Atom (Ident, v) } :: elems ~puns ~leaf env rest
    | e :: rest when (match e.Sexp.node with List (Paren, [ a; b ]) -> is_ell a && is_ell b | _ -> false) ->
        (* escape: the literal `...` atom; a following `...` is not a repetition *)
        let a = match e.node with List (_, [ _; b ]) -> b | _ -> e in
        { a with mark = None } :: elems ~puns ~leaf env rest
    | e :: rest ->
        let rec count n = function d :: r when is_ell d -> count (n + 1) r | r -> (n, r) in
        let k, rest' = if is_ell e then (0, rest) else count 0 rest in
        rep ~leaf k env e @ elems ~puns ~leaf env rest'
  and rep ~leaf k env t =
    if k = 0 then [ leaf env t ]
    else
      let manys =
        List.sort_uniq compare (idents t)
        |> List.filter_map (fun x ->
               match List.assoc_opt x env with Some (Many l) -> Some (x, l) | _ -> None)
      in
      match manys with
      | [] -> invalid_arg "`...` in template has no repeating pattern variable"
      | (x0, l0) :: _ ->
          let manys = List.map (fun (x, l) -> (x, Array.of_list l)) manys in
          let l0 = Array.of_list l0 in
          let n = Array.length l0 in
          List.iter
            (fun (x, l) ->
              if Array.length l <> n then
                invalid_arg
                  (Printf.sprintf "pattern variables `%s` (%d) and `%s` (%d) repeat different numbers of times"
                     x0 n x (Array.length l)))
            manys;
          List.concat
            (List.init n (fun i ->
                 let env' = List.map (fun (x, l) -> (x, l.(i))) manys @ env in
                 rep ~leaf (k - 1) env' t))
  in
  inst env tmpl

(* ---- usage validation ---- *)

let validate_usage (m : Macro.t) : Diag.t list =
  let bad msg =
    [ Diag.make ~code:"expand/usage-mismatch" ~span:m.def_span ~path:m.def_path
        (Printf.sprintf "%s in :usage of macro `%s`" msg m.name) ]
  in
  (* The usage is exactly one form (expand/usage-shape otherwise). `x ...` in a usage means
     "x repeated", so every `...` atom is dropped before matching. *)
  let r = Reader.read_string ~file:"<usage>" m.usage in
  let rec strip (s : Sexp.t) =
    match s.node with
    | List (br, l) -> { s with node = List (br, List.map strip (List.filter (fun e -> not (is_ell e)) l)) }
    | Atom _ -> s
  in
  match r.tops with
  | top :: rest
    when (not top.broken)
         && (not (List.exists (fun (d : Diag.t) -> d.primary.span.start.off < top.form.span.stop.off) r.diags))
         && (match top.form.node with
            | List (_, h :: _) -> Sexp.ident_name h = Some m.name | _ -> false) ->
      let stop = top.form.span.stop.off in
      if rest <> [] || List.exists (fun (d : Diag.t) -> d.primary.span.start.off >= stop) r.diags then
        let trailing = String.trim (String.sub m.usage stop (String.length m.usage - stop)) in
        [ Diag.make ~code:"expand/usage-shape" ~span:m.def_span ~path:m.def_path
            (Printf.sprintf ":usage of macro `%s` is one form; `%s` follows it" m.name trailing) ]
      else
      let form = strip top.form in
      let ok =
        List.exists
          (fun (c : clause) ->
            Result.is_ok (match_clause ~literals:m.literals ~same_binding:(fun _ _ -> true) c.pat form))
          m.clauses
      in
      if ok then [] else bad (Printf.sprintf ":usage `%s` is not accepted by any clause" m.usage)
  | _ -> bad "expected a well-formed form headed by the macro name"
