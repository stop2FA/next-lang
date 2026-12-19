(* Canonical formatter. See spec/02-surface.md section 5. *)

let width = 100

type fnode = {
  s : Sexp.t;
  text : string; (* atoms only *)
  w : int; (* flat width *)
  kids : fnode list;
  forced : bool; (* must break *)
}

let atom_text (t : Sexp.t) =
  match t.node with
  | Atom (Ident, s) -> ( match t.mark with Some n -> s ^ "#" ^ string_of_int n | None -> s)
  | Atom (_, s) -> s
  | List _ -> ""

let is_list (t : Sexp.t) = match t.node with List _ -> true | _ -> false
let head_name (t : Sexp.t) = match t.node with List (_, h :: _) -> Sexp.ident_name h | _ -> None

(* number of children kept on the head line after the head *)
let head_count = function
  | "fn" -> 4
  | "lemma" -> 2
  | "val" -> 3
  | "functor" -> 2
  | _ -> 1

let top_forced = [ "fn"; "val"; "type"; "module"; "functor"; "sig"; "defmacro"; "lemma" ]

let build (root : Sexp.t) ~top =
  let rec go (t : Sexp.t) ~top ~forced =
    match t.node with
    | Atom _ ->
        let text = atom_text t in
        { s = t; text; w = String.length text; kids = []; forced = false }
    | List (_, l) ->
        let name = head_name t in
        let bind_forced =
          match (name, l) with
          | Some ("let" | "let?" | "letrec"), _ :: { node = List (_, bs); _ } :: _ ->
              List.compare_length_with bs 2 >= 0
          | _ -> false
        in
        let self_forced =
          forced || bind_forced
          || (match name with
             | Some ("match" | "gadt") -> List.compare_length_with l 3 >= 0
             | Some n when top && List.mem n top_forced -> List.exists is_list l
             | _ -> false)
        in
        let kids = List.mapi (fun i k -> go k ~top:false ~forced:(bind_forced && i = 1 && is_list k)) l in
        let w = List.fold_left (fun a k -> a + k.w) 2 kids + max 0 (List.length kids - 1) in
        { s = t; text = ""; w; kids; forced = self_forced }
  in
  go root ~top ~forced:false

let format (r : Reader.result) : string =
  let b = Buffer.create 4096 in
  let ls = ref 0 in
  let col () = Buffer.length b - !ls in
  let add = Buffer.add_string b in
  let nl_indent n =
    Buffer.add_char b '\n';
    ls := Buffer.length b;
    add (String.make n ' ')
  in
  let rec flat f =
    match f.s.node with
    | Atom _ -> add f.text
    | List (br, _) ->
        let o, c = Sexp.bracket_chars br in
        Buffer.add_char b o;
        List.iteri (fun i k -> if i > 0 then Buffer.add_char b ' '; flat k) f.kids;
        Buffer.add_char b c
  in
  let flattable f = not f.forced in
  let rec take n l =
    match l with
    | x :: t when n > 0 ->
        let a, d = take (n - 1) t in
        (x :: a, d)
    | _ -> ([], l)
  in
  (* how many of [cands] (all candidate head-line children) fit on the head line *)
  let fit_count ~base ~trail ~total cands =
    let rec go acc i = function
      | [] -> i
      | k :: tl ->
          if not (flattable k) then i + 1
          else
            let need = acc + 1 + k.w + if i + 1 = total then trail + 1 else 0 in
            if need <= width then go (acc + 1 + k.w) (i + 1) tl else i
    in
    go base 0 cands
  in
  let rec pr f ~trail =
    match f.s.node with
    | Atom _ -> add f.text
    | List (br, _) ->
        let o, c = Sexp.bracket_chars br in
        if f.kids = [] || (flattable f && col () + f.w + trail <= width) then flat f
        else begin
          let c0 = col () in
          Buffer.add_char b o;
          let head = List.hd f.kids and rest = List.tl f.kids in
          let atom_head = not (is_list head.s) in
          let nrest = List.length rest in
          let on_head, below, ind =
              let hl =
                if not (flattable head) then 0
                else if atom_head then
                  match head_name f.s with Some n -> head_count n | None -> 1
                else match rest with g :: _ when head_name g.s = Some "when" -> 1 | _ -> 0
              in
              let hl = min hl nrest in
              let cands, _ = take hl rest in
              let n = fit_count ~base:(c0 + 1 + head.w) ~trail ~total:nrest cands in
              let on_head, below = take n rest in
              (on_head, below, if atom_head then c0 + 2 else c0 + 1)
          in
          pr head ~trail:(if rest = [] then trail + 1 else 0);
          let n_on = List.length on_head in
          List.iteri
            (fun i k ->
              add " ";
              pr k ~trail:(if below = [] && i + 1 = n_on then trail + 1 else 0))
            on_head;
          let n = List.length below in
          List.iteri
            (fun i k ->
              nl_indent ind;
              pr k ~trail:(if i = n - 1 then trail + 1 else 0))
            below;
          Buffer.add_char b c
        end
  in
  List.iteri
    (fun i (t : Sexp.top) ->
      if i > 0 then Buffer.add_char b '\n';
      let f = build t.form ~top:true in
      ls := Buffer.length b;
      pr f ~trail:0;
      Buffer.add_char b '\n')
    r.tops;
  Buffer.contents b
