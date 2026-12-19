(* SPDX-License-Identifier: MIT *)
(* The Stdlib-only runtime helpers that module mode inlines as a local [module Nl_rt = struct ... end],
   so an emitted module needs no nl_rt library. Each [text] is the definition copied verbatim from
   nl/rt/nl_rt.ml, or for a submodule nl_rt.ml re-exports with [module M = M] (Wide, Outcome, Bounded,
   Quota, Ui, Ui_render, Ui_fake_dom, Ui_runtime, Ui_test_env, Ui_test, Guard, Lazy_cell) from
   nl/rt/<lowercase M>.ml (indentation included, comments excluded); nl/tests/unit/test_rt_inline.ml
   keeps them identical. [deps] are the table symbols the text refers to.
   [kind]: a [`Type] entry's text is a type declaration, printed before the values of its module; a
   [`Definition] is too, but defines a variant module mode cannot print as a concrete type
   (Nl_rt_eio.failure), so it has no equation in Rt_inline_eio.types and its constructors
   ([ctors_of]) stand for it.
   Table order is source order, an aliased submodule's entries at its alias line (lazy_cell.ml last: nl_rt.ml
   ends with [module Lazy_cell = Lazy_cell]).
   Rt_inline_eio is the same for Nl_rt_eio. *)

let is_ident_char c = match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true | _ -> false

(* [mel]: the entry's text under --target melange, when it differs; [melange_text]
   prints it in place of [text]. Nl_rt.Wide has one: [int] natively, [Int64.t] under melange's 32-bit
   ints, so the shared text over [Wide.t] is one text on both targets; so do Decimal's parsers whose written
   bounds exceed 32 bits (the target's max_int/min_int there) and mul_div_floor (Int64 there) *)
type entry = { sym : string; text : string; deps : string list; kind : [ `Value | `Type | `Definition ]; mel : string option }

let e sym deps text = { sym; text; deps; kind = `Value; mel = None }
let t sym deps text = { sym; text; deps; kind = `Type; mel = None }
let d sym deps text = { sym; text; deps; kind = `Definition; mel = None }
let em sym deps text mel = { sym; text; deps; kind = `Value; mel = Some mel }
let tm sym deps text mel = { sym; text; deps; kind = `Type; mel = Some mel }

(* the constructors of a [`Definition] entry's text [type x = A of .. | B ..], or of a [`Type] entry's
   text when it is a variant (Nl_rt.Ui.slot, error, meth, so a program naming only
   [Ui.Idle] still selects the type): the leading capitalised word of each [|]-separated case after the
   first [=]. A [`Type] entry is a variant only when every case starts with a constructor (an alias, a
   record or a module type is not); [] for any other entry *)
let ctors_of e =
  let variant_cases i =
    let rhs = String.sub e.text (i + 1) (String.length e.text - i - 1) in
    List.map
      (fun case ->
        let c = String.trim case in
        let n = String.length c in
        let rec go j = if j < n && is_ident_char c.[j] then go (j + 1) else j in
        match c with
        | "" -> `Empty
        | _ when c.[0] >= 'A' && c.[0] <= 'Z' -> let j = go 0 in if j < n && c.[j] = '.' then `Other else `Ctor (String.sub c 0 j)
        | _ -> `Other)
      (String.split_on_char '|' rhs)
  in
  let names cs = List.filter_map (function `Ctor c -> Some c | _ -> None) cs in
  match (e.kind, String.index_opt e.text '=') with
  | `Definition, Some i -> names (variant_cases i)
  | `Type, Some i when String.starts_with ~prefix:"type " (String.trim e.text) ->
      let cs = variant_cases i in
      if List.exists (fun c -> c = `Other) cs then [] else names cs
  | _ -> []

let table =
  [ e "Nl_rt.Aborted" [] {|exception Aborted of string|};
    e "Nl_rt.in_test_child" [] {|let in_test_child = ref false|};
    e "Nl_rt.under_test" [ "Nl_rt.in_test_child" ] {|let under_test () = !in_test_child|};
    e "Nl_rt.last_abort" [] {|let last_abort = ref None|};
    e "Nl_rt.serving" [] {|let serving = ref (fun () -> false)|};
    e "Nl_rt.abort" [ "Nl_rt.Aborted"; "Nl_rt.in_test_child"; "Nl_rt.last_abort"; "Nl_rt.serving" ]
      {|let abort msg =
  if !in_test_child then (
    last_abort := Some msg;
    raise (Aborted msg))
  else if !serving () then raise (Aborted msg)
  else (
    prerr_endline msg;
    exit 2)|};
    e "Nl_rt.todo" [ "Nl_rt.abort" ]
      {|let todo msg = abort ("nl: todo at " ^ msg)|};
    e "Nl_rt.check" [ "Nl_rt.abort" ] {|let check label ok = if not ok then abort ("nl: runtime check failed: " ^ label)|};
    e "Nl_rt.div" [ "Nl_rt.abort" ] {|let div a b = if b = 0 then abort "nl: division by zero" else a / b|};
    e "Nl_rt.rem" [ "Nl_rt.abort" ] {|let rem a b = if b = 0 then abort "nl: division by zero" else a mod b|};
    e "Nl_rt.div_opt" [] {|let div_opt a b = if b = 0 then None else Some (a / b)|};
    e "Nl_rt.Arr.get_opt" []
      {|  let get_opt a i = if i >= 0 && i < Stdlib.Array.length a then Some a.(i) else None|};
    e "Nl_rt.Arr.set_opt" []
      {|  let set_opt a i v =
    if i >= 0 && i < Stdlib.Array.length a then begin
      a.(i) <- v;
      true
    end
    else false|};
    e "Nl_rt.Arr.make" [ "Nl_rt.check" ]
      {|  let make n x =
    check "Arr.make: negative length" (n >= 0);
    check "Arr.make: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.make n x|};
    e "Nl_rt.Arr.init" [ "Nl_rt.check" ]
      {|  let init n f =
    check "Arr.init: negative length" (n >= 0);
    check "Arr.init: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.init n f|};
    t "Nl_rt.Iarray.t" []
      {|  type 'a t = 'a array|};
    e "Nl_rt.Iarray.of_list" []
      {|  let of_list = Stdlib.Array.of_list|};
    e "Nl_rt.Iarray.init" [ "Nl_rt.check" ]
      {|  let init n f =
    check "Iarray.init: negative length" (n >= 0);
    check "Iarray.init: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.init n f|};
    e "Nl_rt.Iarray.get_opt" []
      {|  let get_opt a i = if i >= 0 && i < Stdlib.Array.length a then Some a.(i) else None|};
    e "Nl_rt.Iarray.get" [ "Nl_rt.check" ]
      {|  let get a i =
    check "Iarray.get: index out of bounds" (i >= 0 && i < Stdlib.Array.length a);
    a.(i)|};
    e "Nl_rt.Iarray.length" []
      {|  let length = Stdlib.Array.length|};
    e "Nl_rt.Iarray.to_list" []
      {|  let to_list = Stdlib.Array.to_list|};
    e "Nl_rt.List.hd_opt" [] {|  let hd_opt = function [] -> None | x :: _ -> Some x|};
    e "Nl_rt.List.tl_opt" [] {|  let tl_opt = function [] -> None | _ :: t -> Some t|};
    e "Nl_rt.List.last_opt" [] {|  let rec last_opt = function [] -> None | [ x ] -> Some x | _ :: t -> last_opt t|};
    e "Nl_rt.List.nth_opt" [] {|  let nth_opt l n = if n < 0 then None else Stdlib.List.nth_opt l n|};
    e "Nl_rt.List.init" [ "Nl_rt.check" ]
      {|  let init n f =
    check "List.init: negative length" (n >= 0);
    Stdlib.List.init n f|};
    e "Nl_rt.List.take" []
      {|  let take n l =
    let rec go n l acc = match l with x :: t when n > 0 -> go (n - 1) t (x :: acc) | _ -> Stdlib.List.rev acc in
    go n l []|};
    e "Nl_rt.List.drop" []
      {|  let rec drop n l = match l with _ :: t when n > 0 -> drop (n - 1) t | _ -> l|};
    e "Nl_rt.List.combine_opt" []
      {|  let combine_opt a b = try Some (Stdlib.List.combine a b) with Invalid_argument _ -> None|};
    e "Nl_rt.String.get_opt" []
      {|  let get_opt s i = if i >= 0 && i < Stdlib.String.length s then Some s.[i] else None|};
    e "Nl_rt.String.sub_opt" []
      {|  let sub_opt s pos len =
    let n = Stdlib.String.length s in
    if pos >= 0 && pos <= n && len >= 0 && len <= n - pos then Some (Stdlib.String.sub s pos len)
    else None|};
    e "Nl_rt.String.starts_with" [] {|  let starts_with s prefix = Stdlib.String.starts_with ~prefix s|};
    e "Nl_rt.String.ends_with" [] {|  let ends_with s suffix = Stdlib.String.ends_with ~suffix s|};
    e "Nl_rt.String.to_list" [] {|  let to_list s = Stdlib.List.of_seq (Stdlib.String.to_seq s)|};
    e "Nl_rt.String.of_list" [] {|  let of_list cs = Stdlib.String.of_seq (Stdlib.List.to_seq cs)|};
    e "Nl_rt.String.make" [ "Nl_rt.check" ]
      {|  let make n c =
    check "String.make: negative length" (n >= 0);
    check "String.make: length too large" (n <= Stdlib.Sys.max_string_length);
    Stdlib.String.make n c|};
    e "Nl_rt.String.index_from_opt" []
      {|  let index_from_opt s i c = if i >= 0 && i <= Stdlib.String.length s then Stdlib.String.index_from_opt s i c else None|};
    e "Nl_rt.String.init" [ "Nl_rt.check" ]
      {|  let init n f =
    check "String.init: negative length" (n >= 0);
    check "String.init: length too large" (n <= Stdlib.Sys.max_string_length);
    Stdlib.String.init n f|};
    e "Nl_rt.String.find_opt" []
      {|  let find_opt s needle =
    let n = Stdlib.String.length s and m = Stdlib.String.length needle in
    let rec at i j = j >= m || (s.[i + j] = needle.[j] && at i (j + 1)) in
    let rec go i = if i + m > n then None else if at i 0 then Some i else go (i + 1) in
    go 0|};
    e "Nl_rt.String.replace_all" []
      {|  let replace_all s needle by =
    let n = Stdlib.String.length s and m = Stdlib.String.length needle in
    if m = 0 then s
    else begin
      let b = Stdlib.Buffer.create n in
      let rec at i j = j >= m || (s.[i + j] = needle.[j] && at i (j + 1)) in
      let rec go i =
        if i + m > n then Stdlib.Buffer.add_string b (Stdlib.String.sub s i (n - i))
        else if at i 0 then (Stdlib.Buffer.add_string b by; go (i + m))
        else (Stdlib.Buffer.add_char b s.[i]; go (i + 1))
      in
      go 0;
      Stdlib.Buffer.contents b
    end|};
    e "Nl_rt.String.split_on" []
      {|  let split_on sep s =
    let n = Stdlib.String.length s and m = Stdlib.String.length sep in
    if m = 0 then [ s ]
    else begin
      let rec at i j = j >= m || (s.[i + j] = sep.[j] && at i (j + 1)) in
      let rec go start i acc =
        if i + m > n then Stdlib.List.rev (Stdlib.String.sub s start (n - start) :: acc)
        else if at i 0 then go (i + m) (i + m) (Stdlib.String.sub s start (i - start) :: acc)
        else go start (i + 1) acc
      in
      go 0 0 []
    end|};
    e "Nl_rt.Int.of_float" []
      {|  let of_float f =
    if Float.is_nan f || f < Stdlib.Float.of_int Stdlib.min_int || f >= Stdlib.Float.of_int Stdlib.max_int
    then None
    else Some (Stdlib.truncate f)|};
    e "Nl_rt.Char.chr_opt" [] {|  let chr_opt n = if n >= 0 && n <= 255 then Some (Stdlib.Char.chr n) else None|};
    e "Nl_rt.Char.to_string" [] {|  let to_string c = Stdlib.String.make 1 c|};
    e "Nl_rt.Char.is_digit" [] {|  let is_digit c = c >= '0' && c <= '9'|};
    e "Nl_rt.Char.is_alpha" [] {|  let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')|};
    e "Nl_rt.Char.is_space" [] {|  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'|};
    e "Nl_rt.Option.value" [] {|  let value o default = match o with Some x -> x | None -> default|};
    e "Nl_rt.Option.fold" [] {|  let fold none some = function None -> none | Some x -> some x|};
    e "Nl_rt.Result.value" [] {|  let value r default = match r with Ok x -> x | Error _ -> default|};
    e "Nl_rt.Result.fold" [] {|  let fold ok error = function Ok x -> ok x | Error e -> error e|};
    e "Nl_rt.Result.equal" []
      {|  let equal ok error a b =
    match (a, b) with Ok x, Ok y -> ok x y | Error x, Error y -> error x y | _ -> false|};
    e "Nl_rt.Result.compare" []
      {|  let compare ok error a b =
    match (a, b) with
    | Ok x, Ok y -> ok x y
    | Error x, Error y -> error x y
    | Ok _, Error _ -> -1
    | Error _, Ok _ -> 1|};
    e "Nl_rt.Hashtbl.to_list" []
      {|  let to_list t =
    Stdlib.List.sort (fun (a, _) (b, _) -> Stdlib.compare a b) (Stdlib.Hashtbl.fold (fun k v acc -> (k, v) :: acc) t [])|};
    e "Nl_rt.rem_opt" [] {|let rem_opt a b = if b = 0 then None else Some (a mod b)|};
    t "Nl_rt.Pp.t" []
      {|  type 'a t = Format.formatter -> 'a -> unit|};
    e "Nl_rt.Pp.int" []
      {|  let int f x = Format.fprintf f "%d" x|};
    e "Nl_rt.Pp.float" []
      {|  let float f x = if x = 0. && 1. /. x < 0. then Format.pp_print_string f "-0." else Format.fprintf f "%F" x|};
    e "Nl_rt.Pp.string" []
      {|  let string f x = Format.fprintf f "%S" x|};
    e "Nl_rt.Pp.char" []
      {|  let char f x = Format.fprintf f "%C" x|};
    e "Nl_rt.Pp.bool" []
      {|  let bool f x = Format.fprintf f "%b" x|};
    e "Nl_rt.Pp.unit" []
      {|  let unit f () = Format.pp_print_string f "()"|};
    e "Nl_rt.Pp.seq" []
      {|  let seq op cl pp f l =
    Format.pp_print_string f op;
    Stdlib.List.iteri
      (fun i x ->
        if i > 0 then Format.pp_print_string f "; ";
        pp f x)
      l;
    Format.pp_print_string f cl|};
    e "Nl_rt.Pp.list" [ "Nl_rt.Pp.seq" ]
      {|  let list pp f l = seq "[" "]" pp f l|};
    e "Nl_rt.Pp.array" [ "Nl_rt.Pp.seq" ]
      {|  let array pp f a = seq "[|" "|]" pp f (Stdlib.Array.to_list a)|};
    e "Nl_rt.Pp.tuple" []
      {|  let tuple f ps =
    Format.pp_print_string f "(";
    Stdlib.List.iteri
      (fun i p ->
        if i > 0 then Format.pp_print_string f ", ";
        p f)
      ps;
    Format.pp_print_string f ")"|};
    e "Nl_rt.Pp.record" []
      {|  let record f fields =
    Format.pp_print_string f "{ ";
    Stdlib.List.iteri
      (fun i (name, p) ->
        if i > 0 then Format.pp_print_string f "; ";
        Format.pp_print_string f name;
        Format.pp_print_string f " = ";
        p f)
      fields;
    Format.pp_print_string f " }"|};
    e "Nl_rt.Pp.ctor" [ "Nl_rt.Pp.tuple" ]
      {|  let ctor f name args =
    match args with
    | [] -> Format.pp_print_string f name
    | [ a ] ->
        let s = Format.asprintf "%t" a in
        if Stdlib.String.length s > 0 && Stdlib.String.get s 0 = '-' then Format.fprintf f "(%s (%s))" name s
        else Format.fprintf f "(%s %s)" name s
    | _ -> Format.fprintf f "(%s %t)" name (fun f -> tuple f args)|};
    e "Nl_rt.Pp.option" [ "Nl_rt.Pp.ctor" ]
      {|  let option pp f = function
    | None -> Format.pp_print_string f "None"
    | Some x -> ctor f "Some" [ (fun f -> pp f x) ]|};
    e "Nl_rt.Pp.result" [ "Nl_rt.Pp.ctor" ]
      {|  let result pa pe f = function
    | Ok x -> ctor f "Ok" [ (fun f -> pa f x) ]
    | Error e -> ctor f "Error" [ (fun f -> pe f e) ]|};
    e "Nl_rt.Pp.opaque" []
      {|  let opaque f _ = Format.pp_print_string f "<opaque>"|};
    e "Nl_rt.Pp.to_string" []
      {|  let to_string pp x = Format.asprintf "%a" pp x|};
    tm "Nl_rt.Wide.t" [] {|type t = int|}
      {|type t = Stdlib.Int64.t|};
    em "Nl_rt.Wide.zero" [ "Nl_rt.Wide.t" ] {|let zero : t = 0|}
      {|let zero : t = 0L|};
    em "Nl_rt.Wide.one" [ "Nl_rt.Wide.t" ] {|let one : t = 1|}
      {|let one : t = 1L|};
    em "Nl_rt.Wide.of_int" [ "Nl_rt.Wide.t" ] {|let of_int (x : int) : t = x|}
      {|let of_int (x : int) : t = Stdlib.Int64.of_int x|};
    em "Nl_rt.Wide.to_int" [ "Nl_rt.Wide.t" ] {|let to_int (x : t) : int = x|}
      {|let to_int (x : t) : int = Stdlib.Int64.to_int x|};
    em "Nl_rt.Wide.to_int_opt" [ "Nl_rt.Wide.t" ] {|let to_int_opt (x : t) : int option = Some x|}
      {|let to_int_opt (x : t) : int option =
  if Stdlib.Int64.compare x (-2147483648L) >= 0 && Stdlib.Int64.compare x 2147483647L <= 0 then Some (Stdlib.Int64.to_int x) else None|};
    em "Nl_rt.Wide.of_string" [ "Nl_rt.Wide.t" ] {|let of_string (s : string) : t = Stdlib.int_of_string s|}
      {|let of_string (s : string) : t = Stdlib.Int64.of_string s|};
    em "Nl_rt.Wide.to_string" [ "Nl_rt.Wide.t" ] {|let to_string (x : t) : string = Stdlib.string_of_int x|}
      {|let to_string (x : t) : string = Stdlib.Int64.to_string x|};
    em "Nl_rt.Wide.to_float" [ "Nl_rt.Wide.t" ] {|let to_float (x : t) : float = Stdlib.float_of_int x|}
      {|let to_float (x : t) : float = Stdlib.Int64.to_float x|};
    em "Nl_rt.Wide.of_float_floor" [ "Nl_rt.Wide.t" ] {|let of_float_floor (x : float) : t = Stdlib.int_of_float (Stdlib.floor x)|}
      {|let of_float_floor (x : float) : t = Stdlib.Int64.of_float (Stdlib.floor x)|};
    em "Nl_rt.Wide.add" [ "Nl_rt.Wide.t" ] {|let add (a : t) (b : t) : t = a + b|}
      {|let add (a : t) (b : t) : t = Stdlib.Int64.add a b|};
    em "Nl_rt.Wide.sub" [ "Nl_rt.Wide.t" ] {|let sub (a : t) (b : t) : t = a - b|}
      {|let sub (a : t) (b : t) : t = Stdlib.Int64.sub a b|};
    em "Nl_rt.Wide.mul" [ "Nl_rt.Wide.t" ] {|let mul (a : t) (b : t) : t = a * b|}
      {|let mul (a : t) (b : t) : t = Stdlib.Int64.mul a b|};
    em "Nl_rt.Wide.neg" [ "Nl_rt.Wide.t" ] {|let neg (x : t) : t = -x|}
      {|let neg (x : t) : t = Stdlib.Int64.neg x|};
    em "Nl_rt.Wide.abs" [ "Nl_rt.Wide.t" ] {|let abs (x : t) : t = Stdlib.abs x|}
      {|let abs (x : t) : t = Stdlib.Int64.abs x|};
    em "Nl_rt.Wide.succ" [ "Nl_rt.Wide.t" ] {|let succ (x : t) : t = x + 1|}
      {|let succ (x : t) : t = Stdlib.Int64.succ x|};
    em "Nl_rt.Wide.pred" [ "Nl_rt.Wide.t" ] {|let pred (x : t) : t = x - 1|}
      {|let pred (x : t) : t = Stdlib.Int64.pred x|};
    em "Nl_rt.Wide.div" [ "Nl_rt.Wide.t" ] {|let div (a : t) (b : t) : t = a / b|}
      {|let div (a : t) (b : t) : t = Stdlib.Int64.div a b|};
    em "Nl_rt.Wide.rem" [ "Nl_rt.Wide.t" ] {|let rem (a : t) (b : t) : t = a mod b|}
      {|let rem (a : t) (b : t) : t = Stdlib.Int64.rem a b|};
    em "Nl_rt.Wide.fdiv" [ "Nl_rt.Wide.t" ] {|let fdiv (a : t) (b : t) : t =
  let q = a / b in
  if a mod b <> 0 && (a < 0) <> (b < 0) then q - 1 else q|}
      {|let fdiv (a : t) (b : t) : t =
  let q = Stdlib.Int64.div a b in
  if (not (Stdlib.Int64.equal (Stdlib.Int64.rem a b) 0L)) && (Stdlib.Int64.compare a 0L < 0) <> (Stdlib.Int64.compare b 0L < 0) then Stdlib.Int64.pred q else q|};
    em "Nl_rt.Wide.fmod" [ "Nl_rt.Wide.t"; "Nl_rt.Wide.fdiv" ] {|let fmod (a : t) (b : t) : t = a - (b * fdiv a b)|}
      {|let fmod (a : t) (b : t) : t = Stdlib.Int64.sub a (Stdlib.Int64.mul b (fdiv a b))|};
    em "Nl_rt.Wide.compare" [ "Nl_rt.Wide.t" ] {|let compare (a : t) (b : t) : int = Stdlib.Int.compare a b|}
      {|let compare (a : t) (b : t) : int = Stdlib.Int64.compare a b|};
    em "Nl_rt.Wide.equal" [ "Nl_rt.Wide.t" ] {|let equal (a : t) (b : t) : bool = Stdlib.Int.equal a b|}
      {|let equal (a : t) (b : t) : bool = Stdlib.Int64.equal a b|};
    em "Nl_rt.Wide.min" [ "Nl_rt.Wide.t" ] {|let min (a : t) (b : t) : t = Stdlib.Int.min a b|}
      {|let min (a : t) (b : t) : t = if Stdlib.Int64.compare a b <= 0 then a else b|};
    em "Nl_rt.Wide.max" [ "Nl_rt.Wide.t" ] {|let max (a : t) (b : t) : t = Stdlib.Int.max a b|}
      {|let max (a : t) (b : t) : t = if Stdlib.Int64.compare a b >= 0 then a else b|};
    em "Nl_rt.Wide.max_int" [ "Nl_rt.Wide.t" ] {|let max_int : t = Stdlib.max_int|}
      {|let max_int : t = Stdlib.Int64.max_int|};
    em "Nl_rt.Wide.min_int" [ "Nl_rt.Wide.t" ] {|let min_int : t = Stdlib.min_int|}
      {|let min_int : t = Stdlib.Int64.min_int|};
    em "Nl_rt.Wide.hash" [ "Nl_rt.Wide.t" ] {|let hash (x : t) : int = Stdlib.Hashtbl.hash x|}
      {|let hash (x : t) : int = Stdlib.Hashtbl.hash x|};
    em "Nl_rt.Wide.land_max_int" [ "Nl_rt.Wide.t" ] {|let land_max_int (x : t) : t = x land Stdlib.max_int|}
      {|let land_max_int (x : t) : t = Stdlib.Int64.logand x Stdlib.Int64.max_int|};
    e "Nl_rt.Wide.us_per_second" [ "Nl_rt.Wide.of_int" ]
      {|let us_per_second = of_int 1_000_000|};
    e "Nl_rt.Wide.us_per_minute" [ "Nl_rt.Wide.of_int"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.us_per_second" ]
      {|let us_per_minute = mul us_per_second (of_int 60)|};
    e "Nl_rt.Wide.us_per_hour" [ "Nl_rt.Wide.of_int"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.us_per_minute" ]
      {|let us_per_hour = mul us_per_minute (of_int 60)|};
    e "Nl_rt.Wide.us_per_day" [ "Nl_rt.Wide.of_int"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.us_per_hour" ]
      {|let us_per_day = mul us_per_hour (of_int 24)|};
    e "Nl_rt.Hash.init" [] {|  let init = 0|};
    e "Nl_rt.Hash.fold_int" [] {|  let fold_int st x = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Hash.fold_float" [ "Nl_rt.Hash.fold_int" ] {|  let fold_float st x = fold_int st (Stdlib.Hashtbl.hash x)|};
    e "Nl_rt.Hash.fold_string" [ "Nl_rt.Hash.fold_int" ] {|  let fold_string st x = fold_int st (Stdlib.Hashtbl.hash x)|};
    e "Nl_rt.Hash.fold_char" [ "Nl_rt.Hash.fold_int" ] {|  let fold_char st x = fold_int st (Stdlib.Hashtbl.hash x)|};
    e "Nl_rt.Hash.fold_bool" [ "Nl_rt.Hash.fold_int" ] {|  let fold_bool st x = fold_int st (Stdlib.Hashtbl.hash x)|};
    e "Nl_rt.Hash.fold_unit" [ "Nl_rt.Hash.fold_int" ] {|  let fold_unit st () = fold_int st 0|};
    e "Nl_rt.Hash.finish" [] {|  let finish st = st|};
    e "Nl_rt.Seq.take" []
      {|  let take n s = Stdlib.Seq.take (if n < 0 then 0 else n) s|};
    e "Nl_rt.Float.to_fixed" [] {|  let to_fixed n x = Printf.sprintf "%.*f" n x|};
    e "Nl_rt.Float.round" []
      {|  let round x =
    let pos a = let f = Stdlib.floor a in if a -. f >= 0.5 then f +. 1. else f in
    if x < 0. then -.(pos (-.x)) else pos x|};
    e "Nl_rt.Float.to_string" []
      {|  let to_string x = if x = 0. && 1. /. x < 0. then "-0." else Stdlib.string_of_float x|};
    e "Nl_rt.Float.of_string_opt" []
      {|  let of_string_opt s =
    let t = Stdlib.String.concat "" (Stdlib.String.split_on_char '_' s) in
    let n = Stdlib.String.length t in
    let sub i j = Stdlib.String.sub t i (j - i) in
    let rec skip p i = if i < n && p (Stdlib.String.get t i) then skip p (i + 1) else i in
    let space c = c = ' ' || c = '\t' || c = '\n' || c = '\011' || c = '\012' || c = '\r' in
    let dec c = c >= '0' && c <= '9' in
    let hex c = dec c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
    let alnum c = hex c || (c >= 'g' && c <= 'z') || (c >= 'G' && c <= 'Z') in
    let at i c = i < n && Stdlib.Char.lowercase_ascii (Stdlib.String.get t i) = c in
    let sign i = if i < n && (Stdlib.String.get t i = '+' || Stdlib.String.get t i = '-') then i + 1 else i in
    let b = skip space 0 in
    let m = sign b in
    let head = sub b m in
    let word = Stdlib.String.lowercase_ascii (sub m n) in
    let number pre d e ws i =
      let j = skip d i in
      let k = if at j '.' then skip d (j + 1) else j in
      let frac = if k > j then sub (j + 1) k else "" in
      let mant = (if j > i then sub i j else "0") ^ if frac = "" then "" else "." ^ frac in
      if j = i && frac = "" then None
      else if k = n then Some (head ^ pre ^ mant ^ if e = 'p' then "p0" else "")
      else if at k e then
        let x = if ws then skip space (k + 1) else k + 1 in
        let y = skip dec (sign x) in
        if y > sign x && y = n then Some (head ^ pre ^ mant ^ Stdlib.String.make 1 e ^ sub x y) else None
      else None
    in
    let canon =
      if word = "nan" || word = "inf" || word = "infinity" then Some (head ^ word)
      else if n - m >= 5 && Stdlib.String.sub word 0 4 = "nan(" && Stdlib.String.get t (n - 1) = ')' && skip alnum (m + 4) = n - 1 then
        Some (head ^ "nan")
      else if at m '0' && at (m + 1) 'x' then number "0x" hex 'p' (b = 0) (m + 2)
      else number "" dec 'e' false m
    in
    match canon with Some c -> Stdlib.float_of_string_opt c | None -> None|};
    e "Nl_rt.Json_write.escape_into" []
      {|  let escape_into b s =
    Stdlib.String.iter
      (fun c ->
        match c with
        | '"' -> Stdlib.Buffer.add_string b "\\\""
        | '\\' -> Stdlib.Buffer.add_string b "\\\\"
        | '\n' -> Stdlib.Buffer.add_string b "\\n"
        | '\r' -> Stdlib.Buffer.add_string b "\\r"
        | '\t' -> Stdlib.Buffer.add_string b "\\t"
        | '\b' -> Stdlib.Buffer.add_string b "\\b"
        | '\012' -> Stdlib.Buffer.add_string b "\\f"
        | c when Stdlib.Char.code c < 0x20 -> Stdlib.Buffer.add_string b (Stdlib.Printf.sprintf "\\u%04x" (Stdlib.Char.code c))
        | c -> Stdlib.Buffer.add_char b c)
      s|};
    e "Nl_rt.Json_write.string" [ "Nl_rt.Json_write.escape_into" ]
      {|  let string s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s + 2) in
    Stdlib.Buffer.add_char b '"';
    escape_into b s;
    Stdlib.Buffer.add_char b '"';
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Json_write.int" [] {|  let int n = Stdlib.string_of_int n|};
    e "Nl_rt.Json_write.bool" [] {|  let bool x = if x then "true" else "false"|};
    e "Nl_rt.Json_write.null" [] {|  let null = "null"|};
    e "Nl_rt.Json_write.float" [ "Nl_rt.abort" ]
      {|  let float x =
    if x <> x || x = Stdlib.infinity || x = Stdlib.neg_infinity then abort "nl: to-req-json: NaN or infinity in a float"
    else if x = 0.0 && 1.0 /. x < 0.0 then "-0.0"
    else
      let g p = Stdlib.Printf.sprintf "%.*g" p x in
      let s = if Stdlib.float_of_string (g 15) = x then g 15 else if Stdlib.float_of_string (g 16) = x then g 16 else g 17 in
      if Stdlib.String.for_all (fun c -> c = '-' || (c >= '0' && c <= '9')) s then s ^ ".0" else s|};
    e "Nl_rt.Json_write.array" []
      {|  let array items =
    let b = Stdlib.Buffer.create 64 in
    Stdlib.Buffer.add_char b '[';
    Stdlib.List.iteri (fun i s -> if i > 0 then Stdlib.Buffer.add_char b ','; Stdlib.Buffer.add_string b s) items;
    Stdlib.Buffer.add_char b ']';
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Json_write.obj" [ "Nl_rt.Json_write.escape_into" ]
      {|  let obj kvs =
    let b = Stdlib.Buffer.create 64 in
    Stdlib.Buffer.add_char b '{';
    Stdlib.List.iteri
      (fun i (k, v) ->
        if i > 0 then Stdlib.Buffer.add_char b ',';
        Stdlib.Buffer.add_char b '"';
        escape_into b k;
        Stdlib.Buffer.add_string b "\":";
        Stdlib.Buffer.add_string b v)
      kvs;
    Stdlib.Buffer.add_char b '}';
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Json_write.to_text" [] {|  let to_text (s : string) : string = s|};
    e "Nl_rt.Req.of_string" []
      {|  let of_string (s : string) : string = s|};
    e "Nl_rt.Req.unchecked" []
      {|  let unchecked (s : string) : string = s|};
    e "Nl_rt.Req.length" []
      {|  let length s = Stdlib.String.length s|};
    e "Nl_rt.Req.equal" []
      {|  let equal (s : string) (t : string) = Stdlib.String.equal s t|};
    e "Nl_rt.Req.starts_with" []
      {|  let starts_with s prefix = Stdlib.String.starts_with ~prefix s|};
    e "Nl_rt.Req.ends_with" []
      {|  let ends_with s suffix = Stdlib.String.ends_with ~suffix s|};
    e "Nl_rt.Req.contains" []
      {|  let contains s sub =
    let n = Stdlib.String.length s and m = Stdlib.String.length sub in
    let rec at i = i + m <= n && (Stdlib.String.sub s i m = sub || at (i + 1)) in
    at 0|};
    e "Nl_rt.Req.contains_char" []
      {|  let contains_char s c = Stdlib.String.contains s c|};
    e "Nl_rt.Req.index_opt" []
      {|  let index_opt s c = Stdlib.String.index_opt s c|};
    e "Nl_rt.Req.rindex_opt" []
      {|  let rindex_opt s c = Stdlib.String.rindex_opt s c|};
    e "Nl_rt.Req.sub_opt" []
      {|  let sub_opt s pos len =
    let n = Stdlib.String.length s in
    if pos >= 0 && pos <= n && len >= 0 && len <= n - pos then Some (Stdlib.String.sub s pos len)
    else None|};
    e "Nl_rt.Req.split" []
      {|  let split c s = Stdlib.String.split_on_char c s|};
    e "Nl_rt.Req.trim" []
      {|  let trim s = Stdlib.String.trim s|};
    e "Nl_rt.Req.lowercase" []
      {|  let lowercase s = Stdlib.String.lowercase_ascii s|};
    e "Nl_rt.Req.uppercase" []
      {|  let uppercase s = Stdlib.String.uppercase_ascii s|};
    e "Nl_rt.Req.append" []
      {|  let append (a : string) (b : string) = a ^ b|};
    e "Nl_rt.Req.all_bytes" []
      {|  let all_bytes f s = Stdlib.String.for_all f s|};
    e "Nl_rt.Req.segment_opt" [ "Nl_rt.Req.all_bytes" ]
      {|  let segment_opt s =
    let ok c = c <> '/' && c <> '\\' && c >= ' ' && c <> '\127' in
    if s <> "" && Stdlib.String.get s (0) <> '.' && all_bytes ok s then Some s else None|};
    e "Nl_rt.Req.path_opt" [ "Nl_rt.Req.all_bytes" ]
      {|  let path_opt s =
    let ok c = c >= ' ' && c <> '\127' && c <> '\\' in
    if (s = "" || Stdlib.String.get s (0) = '/') && all_bytes ok s
       && not (Stdlib.List.mem ".." (Stdlib.String.split_on_char '/' s))
    then Some s
    else None|};
    e "Nl_rt.Req.header_value_opt" [ "Nl_rt.Req.all_bytes" ]
      {|  let header_value_opt s =
    let ok c = c = '\t' || (c >= ' ' && c <> '\127') in
    if all_bytes ok s then Some s else None|};
    e "Nl_rt.Req.slug_opt" [ "Nl_rt.Req.all_bytes" ]
      {|  let slug_opt s =
    let n = Stdlib.String.length s in
    let ok c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' in
    if n >= 1 && n <= 128 && all_bytes ok s then Some s else None|};
    e "Nl_rt.Req.to_int_opt" [ "Nl_rt.Req.all_bytes" ]
      {|  let to_int_opt s =
    let n = Stdlib.String.length s in
    let start = if n > 0 && Stdlib.String.get s (0) = '-' then 1 else 0 in
    let digit c = c >= '0' && c <= '9' in
    if n > start && all_bytes digit (Stdlib.String.sub s start (n - start)) then int_of_string_opt s
    else None|};
    e "Nl_rt.Req.to_bool_opt" []
      {|  let to_bool_opt s = if s = "true" then Some true else if s = "false" then Some false else None|};
    e "Nl_rt.Req.one_of_opt" []
      {|  let one_of_opt s l = Stdlib.List.find_opt (fun (x : string) -> Stdlib.String.equal x s) l|};
    e "Nl_rt.Req.equal_text" []
      {|  let equal_text (a : string) (b : string) = Stdlib.String.equal a b|};
    e "Nl_rt.Req.compare_text" []
      {|  let compare_text (a : string) (b : string) = Stdlib.String.compare a b|};
    e "Nl_rt.Req.hash_fold_text" []
      {|  let hash_fold_text st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int|};
    e "Nl_rt.Req.text_to_sql" [] {|  let text_to_sql (s : string) : string option = Some s|};
    e "Nl_rt.Html.raw" []
      {|  let raw (s : string) : string = s|};
    e "Nl_rt.Html.text" []
      {|  let text s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s + 16) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | '&' -> Stdlib.Buffer.add_string b "&amp;"
        | '<' -> Stdlib.Buffer.add_string b "&lt;"
        | '>' -> Stdlib.Buffer.add_string b "&gt;"
        | '"' -> Stdlib.Buffer.add_string b "&quot;"
        | '\'' -> Stdlib.Buffer.add_string b "&#39;"
        | '/' -> Stdlib.Buffer.add_string b "&#47;"
        | c when Stdlib.Char.code c < 0x20 || Stdlib.Char.code c = 0x7f ->
            Stdlib.Buffer.add_string b "&#";
            Stdlib.Buffer.add_string b (Stdlib.string_of_int (Stdlib.Char.code c));
            Stdlib.Buffer.add_char b ';'
        | c -> Stdlib.Buffer.add_char b c)
      s;
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Html.of_req" [ "Nl_rt.Html.text" ]
      {|  let of_req s = text s|};
    e "Nl_rt.Html.concat" []
      {|  let concat l = Stdlib.String.concat "" l|};
    e "Nl_rt.Html.empty" []
      {|  let empty = ""|};
    e "Nl_rt.Html.to_string" []
      {|  let to_string (s : string) : string = s|};
    e "Nl_rt.Html.pp_t" []
      {|  let pp_t f (x : string) = Format.fprintf f "%S" x|};
    e "Nl_rt.Html.equal_t" []
      {|  let equal_t (a : string) (b : string) = Stdlib.String.equal a b|};
    e "Nl_rt.Html.compare_t" []
      {|  let compare_t (a : string) (b : string) = Stdlib.String.compare a b|};
    e "Nl_rt.Html.hash_fold_t" []
      {|  let hash_fold_t st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int|};
    e "Nl_rt.Url.of_string_opt" []
      {|  let of_string_opt s =
    let n = Stdlib.String.length s in
    let clean c = c >= ' ' && c <> '\127' && c <> ' ' && c <> '"' && c <> '<' && c <> '>' && c <> '\\' in
    let host_at p = n > p && Stdlib.String.get s (p) <> '/' && Stdlib.String.get s (p) <> '?' && Stdlib.String.get s (p) <> '#' in
    let shape =
      if Stdlib.String.starts_with ~prefix:"https://" s then host_at 8
      else if Stdlib.String.starts_with ~prefix:"http://" s then host_at 7
      else n >= 1 && Stdlib.String.get s (0) = '/' && (n = 1 || Stdlib.String.get s (1) <> '/')
    in
    if shape && Stdlib.String.for_all clean s then Some s else None|};
    e "Nl_rt.Url.of_req_opt" [ "Nl_rt.Url.of_string_opt" ]
      {|  let of_req_opt s = of_string_opt s|};
    e "Nl_rt.Url.percent_encode" []
      {|  let percent_encode s =
    let hex = "0123456789ABCDEF" in
    let b = Stdlib.Buffer.create (Stdlib.String.length s * 3) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Stdlib.Buffer.add_char b c
        | c ->
            Stdlib.Buffer.add_char b '%';
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (Stdlib.Char.code c lsr 4));
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (Stdlib.Char.code c land 15)))
      s;
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Url.with_param" [ "Nl_rt.Url.percent_encode" ]
      {|  let with_param u k v =
    let i = match Stdlib.String.index_opt u '#' with Some i -> i | None -> Stdlib.String.length u in
    let base = Stdlib.String.sub u 0 i and frag = Stdlib.String.sub u i (Stdlib.String.length u - i) in
    base ^ (if Stdlib.String.contains base '?' then "&" else "?") ^ percent_encode k ^ "=" ^ percent_encode v ^ frag|};
    e "Nl_rt.Url.to_string" []
      {|  let to_string (s : string) : string = s|};
    e "Nl_rt.Url.pp_t" []
      {|  let pp_t f (x : string) = Format.fprintf f "%S" x|};
    e "Nl_rt.Url.equal_t" []
      {|  let equal_t (a : string) (b : string) = Stdlib.String.equal a b|};
    e "Nl_rt.Url.compare_t" []
      {|  let compare_t (a : string) (b : string) = Stdlib.String.compare a b|};
    e "Nl_rt.Url.hash_fold_t" []
      {|  let hash_fold_t st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int|};
    e "Nl_rt.Secret.of_string" []
      {|  let of_string (s : string) : string = s|};
    e "Nl_rt.Secret.of_env_opt" []
      {|  let of_env_opt name = Stdlib.Sys.getenv_opt name|};
    e "Nl_rt.Secret.length" []
      {|  let length s = Stdlib.String.length s|};
    e "Nl_rt.Secret.reveal" []
      {|  let reveal (s : string) : string = s|};
    e "Nl_rt.Secret.equal" []
      {|  let equal a b =
    let la = Stdlib.String.length a and lb = Stdlib.String.length b in
    let n = if la > lb then la else lb in
    let d = ref (la lxor lb) in
    for i = 0 to n - 1 do
      let x = if i < la then Stdlib.Char.code (Stdlib.String.get a i) else 0 in
      let y = if i < lb then Stdlib.Char.code (Stdlib.String.get b i) else 0 in
      d := !d lor (x lxor y)
    done;
    !d = 0|};
    e "Nl_rt.Decimal.pow10" []
      {|  let pow10 n =
    let r = ref 1 in
    for _ = 1 to n do r := !r * 10 done;
    !r|};
    e "Nl_rt.Decimal.parse" [ "Nl_rt.Decimal.pow10" ]
      {|  let parse ~scale ~lo ~hi s =
    let n = Stdlib.String.length s in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let start = if neg then 1 else 0 in
    let digit c = c >= '0' && c <= '9' in
    let p = pow10 scale in
    let bound = Stdlib.max hi (-lo) in
    if neg && lo >= 0 then None
    else
      let i = ref start and ip = ref 0 and ok = ref true in
      while !ok && !i < n && digit (Stdlib.String.get s !i) do
        ip := (!ip * 10) + (Stdlib.Char.code (Stdlib.String.get s !i) - 48);
        if !ip > bound / p then ok := false;
        incr i
      done;
      if (not !ok) && !i < n && digit (Stdlib.String.get s !i) then None
      else if !i = start then None
      else begin
        let frac =
          if !i = n then Some 0
          else if Stdlib.String.get s !i <> '.' then None
          else begin
            let digits = n - !i - 1 in
            if digits < 1 || digits > scale then None
            else begin
              let f = ref 0 and good = ref true in
              for j = !i + 1 to n - 1 do
                let c = Stdlib.String.get s j in
                if digit c then f := (!f * 10) + (Stdlib.Char.code c - 48) else good := false
              done;
              if !good then Some (!f * pow10 (scale - digits)) else None
            end
          end
        in
        match frac with
        | None -> None
        | Some f ->
            if not !ok then None
            else
              let w = !ip * p in
              if neg then (if -w >= lo + f && -w - f <= hi then Some (-w - f) else None)
              else if w <= hi - f && w + f >= lo then Some (w + f)
              else None
      end|};
    e "Nl_rt.Decimal.format" [ "Nl_rt.Decimal.pow10" ]
      {|  let format v scale =
    if scale = 0 then string_of_int v
    else
      let p = pow10 scale in
      let sign = if v < 0 then "-" else "" in
      let f = string_of_int (Stdlib.abs (v mod p)) in
      sign ^ string_of_int (Stdlib.abs (v / p)) ^ "." ^ Stdlib.String.make (scale - Stdlib.String.length f) '0' ^ f|};
    e "Nl_rt.Decimal.div_floor" []
      {|  let div_floor a n =
    if n <= 0 then invalid_arg "Decimal.div_floor: divisor must be positive";
    let q = a / n in
    if a mod n < 0 then q - 1 else q|};
    e "Nl_rt.Decimal.div_ceil" []
      {|  let div_ceil a n =
    if n <= 0 then invalid_arg "Decimal.div_ceil: divisor must be positive";
    let q = a / n in
    if a mod n > 0 then q + 1 else q|};
    em "Nl_rt.Decimal.mul_div_floor" [ "Nl_rt.Decimal.div_floor" ]
      {|  let mul_div_floor a b s =
    if s <= 0 || s > 1_000_000_000 then invalid_arg "Decimal.mul_div_floor: scale out of range";
    let a1 = div_floor a s and b1 = div_floor b s in
    let a0 = a - (a1 * s) and b0 = b - (b1 * s) in
    let w = (a1 * b1 * s) + (a1 * b0) + (a0 * b1) + div_floor (a0 * b0) s in
    let fl = float_of_int a *. float_of_int b /. float_of_int s in
    if Stdlib.Float.abs fl > 4.7e18 then None
    else if Stdlib.Float.abs (fl -. float_of_int w) < 4.0e18 then Some w
    else None|}
      {|  let mul_div_floor a b s =
    if s <= 0 || s > 1_000_000_000 then invalid_arg "Decimal.mul_div_floor: scale out of range";
    let x = Stdlib.Int64.mul (Stdlib.Int64.of_int a) (Stdlib.Int64.of_int b) and d = Stdlib.Int64.of_int s in
    let q = Stdlib.Int64.div x d in
    let q = if Stdlib.Int64.compare (Stdlib.Int64.rem x d) 0L < 0 then Stdlib.Int64.pred q else q in
    if Stdlib.Int64.compare q (Stdlib.Int64.of_int Stdlib.min_int) < 0 || Stdlib.Int64.compare q (Stdlib.Int64.of_int Stdlib.max_int) > 0 then None
    else Some (Stdlib.Int64.to_int q)|};
    e "Nl_rt.Decimal.impossible" []
      {|  let impossible () = invalid_arg "Decimal: impossible overflow"|};
    e "Nl_rt.Decimal.mul_bp" [ "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.impossible" ]
      {|  let mul_bp a b = match mul_div_floor a b 10000 with Some r -> r | None -> impossible ()|};
    e "Nl_rt.Decimal.mul_bp_ticks" [ "Nl_rt.Decimal.mul_bp" ]
      {|  let mul_bp_ticks = mul_bp|};
    e "Nl_rt.Decimal.notional" [ "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.impossible" ]
      {|  let notional q p = match mul_div_floor q p 100_000_000 with Some r -> r | None -> impossible ()|};
    e "Nl_rt.Decimal.pnl_of_cents" []
      {|  let pnl_of_cents c = c|};
    e "Nl_rt.Decimal.cents_of_pnl_opt" []
      {|  let cents_of_pnl_opt p = if p < 0 then None else Some p|};
    e "Nl_rt.Decimal.of_sql" []
      {|  let of_sql scale parse (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (
        let digits = match Stdlib.String.index_opt s '.' with Some i -> Stdlib.String.length s - i - 1 | None -> 0 in
        match parse s with
        | Some x when digits = scale -> Ok x
        | _ -> Error (Stdlib.Printf.sprintf "expected a decimal with %d fraction digits" scale))|};
    em "Nl_rt.Decimal.parse_cents" [ "Nl_rt.Decimal.parse" ]
      {|  let parse_cents = parse ~scale:2 ~lo:0 ~hi:1_000_000_000_000_000|}
      {|  let parse_cents = parse ~scale:2 ~lo:0 ~hi:Stdlib.max_int|};
    e "Nl_rt.Decimal.to_string_cents" [ "Nl_rt.Decimal.format" ]
      {|  let to_string_cents v = format v 2|};
    e "Nl_rt.Decimal.pp_cents" [ "Nl_rt.Decimal.format" ]
      {|  let pp_cents f v = Format.fprintf f "%s" (format v 2)|};
    e "Nl_rt.Decimal.equal_cents" []
      {|  let equal_cents (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Decimal.compare_cents" []
      {|  let compare_cents (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Decimal.hash_fold_cents" []
      {|  let hash_fold_cents st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Decimal.cents_to_sql" [ "Nl_rt.Decimal.format" ] {|  let cents_to_sql v = Some (format v 2)|};
    e "Nl_rt.Decimal.cents_of_sql" [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_cents" ] {|  let cents_of_sql v = of_sql 2 parse_cents v|};
    e "Nl_rt.Decimal.cents_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Decimal.format" ] {|  let cents_to_req_json v = Json_write.string (format v 2)|};
    em "Nl_rt.Decimal.parse_pnl" [ "Nl_rt.Decimal.parse" ]
      {|  let parse_pnl = parse ~scale:2 ~lo:(-1_000_000_000_000_000) ~hi:1_000_000_000_000_000|}
      {|  let parse_pnl = parse ~scale:2 ~lo:Stdlib.min_int ~hi:Stdlib.max_int|};
    e "Nl_rt.Decimal.to_string_pnl" [ "Nl_rt.Decimal.format" ]
      {|  let to_string_pnl v = format v 2|};
    e "Nl_rt.Decimal.pp_pnl" [ "Nl_rt.Decimal.format" ]
      {|  let pp_pnl f v = Format.fprintf f "%s" (format v 2)|};
    e "Nl_rt.Decimal.equal_pnl" []
      {|  let equal_pnl (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Decimal.compare_pnl" []
      {|  let compare_pnl (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Decimal.hash_fold_pnl" []
      {|  let hash_fold_pnl st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Decimal.pnl_to_sql" [ "Nl_rt.Decimal.format" ] {|  let pnl_to_sql v = Some (format v 2)|};
    e "Nl_rt.Decimal.pnl_of_sql" [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_pnl" ] {|  let pnl_of_sql v = of_sql 2 parse_pnl v|};
    e "Nl_rt.Decimal.pnl_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Decimal.format" ] {|  let pnl_to_req_json v = Json_write.string (format v 2)|};
    em "Nl_rt.Decimal.parse_ticks" [ "Nl_rt.Decimal.parse" ]
      {|  let parse_ticks = parse ~scale:4 ~lo:0 ~hi:100_000_000_000|}
      {|  let parse_ticks = parse ~scale:4 ~lo:0 ~hi:Stdlib.max_int|};
    e "Nl_rt.Decimal.to_string_ticks" [ "Nl_rt.Decimal.format" ]
      {|  let to_string_ticks v = format v 4|};
    e "Nl_rt.Decimal.pp_ticks" [ "Nl_rt.Decimal.format" ]
      {|  let pp_ticks f v = Format.fprintf f "%s" (format v 4)|};
    e "Nl_rt.Decimal.equal_ticks" []
      {|  let equal_ticks (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Decimal.compare_ticks" []
      {|  let compare_ticks (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Decimal.hash_fold_ticks" []
      {|  let hash_fold_ticks st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Decimal.ticks_to_sql" [ "Nl_rt.Decimal.format" ] {|  let ticks_to_sql v = Some (format v 4)|};
    e "Nl_rt.Decimal.ticks_of_sql" [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_ticks" ] {|  let ticks_of_sql v = of_sql 4 parse_ticks v|};
    e "Nl_rt.Decimal.ticks_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Decimal.format" ] {|  let ticks_to_req_json v = Json_write.string (format v 4)|};
    em "Nl_rt.Decimal.parse_micros" [ "Nl_rt.Decimal.parse" ]
      {|  let parse_micros = parse ~scale:6 ~lo:0 ~hi:1_000_000_000_000|}
      {|  let parse_micros = parse ~scale:6 ~lo:0 ~hi:Stdlib.max_int|};
    e "Nl_rt.Decimal.to_string_micros" [ "Nl_rt.Decimal.format" ]
      {|  let to_string_micros v = format v 6|};
    e "Nl_rt.Decimal.pp_micros" [ "Nl_rt.Decimal.format" ]
      {|  let pp_micros f v = Format.fprintf f "%s" (format v 6)|};
    e "Nl_rt.Decimal.equal_micros" []
      {|  let equal_micros (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Decimal.compare_micros" []
      {|  let compare_micros (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Decimal.hash_fold_micros" []
      {|  let hash_fold_micros st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Decimal.micros_to_sql" [ "Nl_rt.Decimal.format" ] {|  let micros_to_sql v = Some (format v 6)|};
    e "Nl_rt.Decimal.micros_of_sql" [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_micros" ] {|  let micros_of_sql v = of_sql 6 parse_micros v|};
    e "Nl_rt.Decimal.micros_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Decimal.format" ] {|  let micros_to_req_json v = Json_write.string (format v 6)|};
    e "Nl_rt.Decimal.parse_bp" [ "Nl_rt.Decimal.parse" ]
      {|  let parse_bp = parse ~scale:4 ~lo:(-1_000_000) ~hi:1_000_000|};
    e "Nl_rt.Decimal.to_string_bp" [ "Nl_rt.Decimal.format" ]
      {|  let to_string_bp v = format v 4|};
    e "Nl_rt.Decimal.pp_bp" [ "Nl_rt.Decimal.format" ]
      {|  let pp_bp f v = Format.fprintf f "%s" (format v 4)|};
    e "Nl_rt.Decimal.equal_bp" []
      {|  let equal_bp (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Decimal.compare_bp" []
      {|  let compare_bp (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Decimal.hash_fold_bp" []
      {|  let hash_fold_bp st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Decimal.bp_to_sql" [ "Nl_rt.Decimal.format" ] {|  let bp_to_sql v = Some (format v 4)|};
    e "Nl_rt.Decimal.bp_of_sql" [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_bp" ] {|  let bp_of_sql v = of_sql 4 parse_bp v|};
    e "Nl_rt.Decimal.bp_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Decimal.format" ] {|  let bp_to_req_json v = Json_write.string (format v 4)|};
    e "Nl_rt.Sha256.k" []
      {|  let k =
    [| 0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
       0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
       0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl; 0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
       0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
       0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
       0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
       0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
       0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l; 0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l |]|};
    e "Nl_rt.Sha256.hex_of" []
      {|  let hex_of (s : string) : string =
    let digits = "0123456789abcdef" in
    Stdlib.String.init
      (2 * Stdlib.String.length s)
      (fun i ->
        let c = Stdlib.Char.code (Stdlib.String.get s (i / 2)) in
        Stdlib.String.get digits (if i mod 2 = 0 then c lsr 4 else c land 15))|};
    e "Nl_rt.Sha256.raw" [ "Nl_rt.Sha256.k" ]
      {|  let raw (s : string) : string =
    let ( +% ) = Stdlib.Int32.add and ( ^% ) = Stdlib.Int32.logxor and ( &% ) = Stdlib.Int32.logand in
    let shr = Stdlib.Int32.shift_right_logical in
    let rotr x n = Stdlib.Int32.logor (shr x n) (Stdlib.Int32.shift_left x (32 - n)) in
    let len = Stdlib.String.length s in
    let padded = (len + 9 + 63) / 64 * 64 in
    let b = Stdlib.Bytes.make padded '\000' in
    Stdlib.Bytes.blit_string s 0 b 0 len;
    Stdlib.Bytes.set b len '\x80';
    let put_word o (x : int32) =
      for i = 0 to 3 do
        Stdlib.Bytes.set b (o + i) (Stdlib.Char.chr (Stdlib.Int32.to_int (shr x (24 - (8 * i))) land 0xFF))
      done
    in
    put_word (padded - 8) (Stdlib.Int32.of_int (len / 536870912));
    put_word (padded - 4) (Stdlib.Int32.of_int ((len mod 536870912) * 8));
    let get_word o =
      let byte j = Stdlib.Int32.of_int (Stdlib.Char.code (Stdlib.Bytes.get b (o + j))) in
      Stdlib.Int32.logor
        (Stdlib.Int32.logor (Stdlib.Int32.shift_left (byte 0) 24) (Stdlib.Int32.shift_left (byte 1) 16))
        (Stdlib.Int32.logor (Stdlib.Int32.shift_left (byte 2) 8) (byte 3))
    in
    let h = [| 0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l |] in
    let w = Stdlib.Array.make 64 0l in
    let v = Stdlib.Array.make 8 0l in
    for blk = 0 to (padded / 64) - 1 do
      for t = 0 to 15 do
        w.(t) <- get_word ((blk * 64) + (t * 4))
      done;
      for t = 16 to 63 do
        let x = w.(t - 15) and y = w.(t - 2) in
        let s0 = rotr x 7 ^% rotr x 18 ^% shr x 3 in
        let s1 = rotr y 17 ^% rotr y 19 ^% shr y 10 in
        w.(t) <- w.(t - 16) +% s0 +% w.(t - 7) +% s1
      done;
      Stdlib.Array.blit h 0 v 0 8;
      for t = 0 to 63 do
        let e = v.(4) and a = v.(0) in
        let ch = (e &% v.(5)) ^% (Stdlib.Int32.lognot e &% v.(6)) in
        let t1 = v.(7) +% (rotr e 6 ^% rotr e 11 ^% rotr e 25) +% ch +% k.(t) +% w.(t) in
        let maj = (a &% v.(1)) ^% (a &% v.(2)) ^% (v.(1) &% v.(2)) in
        let t2 = (rotr a 2 ^% rotr a 13 ^% rotr a 22) +% maj in
        v.(7) <- v.(6);
        v.(6) <- v.(5);
        v.(5) <- v.(4);
        v.(4) <- v.(3) +% t1;
        v.(3) <- v.(2);
        v.(2) <- v.(1);
        v.(1) <- v.(0);
        v.(0) <- t1 +% t2
      done;
      for i = 0 to 7 do
        h.(i) <- h.(i) +% v.(i)
      done
    done;
    let out = Stdlib.Bytes.create 32 in
    Stdlib.Array.iteri
      (fun i x ->
        for j = 0 to 3 do
          Stdlib.Bytes.set out ((4 * i) + j) (Stdlib.Char.chr (Stdlib.Int32.to_int (shr x (24 - (8 * j))) land 0xFF))
        done)
      h;
    Stdlib.Bytes.to_string out|};
    e "Nl_rt.Sha256.hex" [ "Nl_rt.Sha256.hex_of"; "Nl_rt.Sha256.raw" ]
      {|  let hex (s : string) : string = hex_of (raw s)|};
    e "Nl_rt.Sha512.k" []
      {|  let k =
    [| 0x428a2f98d728ae22L; 0x7137449123ef65cdL; 0xb5c0fbcfec4d3b2fL; 0xe9b5dba58189dbbcL; 0x3956c25bf348b538L;
       0x59f111f1b605d019L; 0x923f82a4af194f9bL; 0xab1c5ed5da6d8118L; 0xd807aa98a3030242L; 0x12835b0145706fbeL;
       0x243185be4ee4b28cL; 0x550c7dc3d5ffb4e2L; 0x72be5d74f27b896fL; 0x80deb1fe3b1696b1L; 0x9bdc06a725c71235L;
       0xc19bf174cf692694L; 0xe49b69c19ef14ad2L; 0xefbe4786384f25e3L; 0x0fc19dc68b8cd5b5L; 0x240ca1cc77ac9c65L;
       0x2de92c6f592b0275L; 0x4a7484aa6ea6e483L; 0x5cb0a9dcbd41fbd4L; 0x76f988da831153b5L; 0x983e5152ee66dfabL;
       0xa831c66d2db43210L; 0xb00327c898fb213fL; 0xbf597fc7beef0ee4L; 0xc6e00bf33da88fc2L; 0xd5a79147930aa725L;
       0x06ca6351e003826fL; 0x142929670a0e6e70L; 0x27b70a8546d22ffcL; 0x2e1b21385c26c926L; 0x4d2c6dfc5ac42aedL;
       0x53380d139d95b3dfL; 0x650a73548baf63deL; 0x766a0abb3c77b2a8L; 0x81c2c92e47edaee6L; 0x92722c851482353bL;
       0xa2bfe8a14cf10364L; 0xa81a664bbc423001L; 0xc24b8b70d0f89791L; 0xc76c51a30654be30L; 0xd192e819d6ef5218L;
       0xd69906245565a910L; 0xf40e35855771202aL; 0x106aa07032bbd1b8L; 0x19a4c116b8d2d0c8L; 0x1e376c085141ab53L;
       0x2748774cdf8eeb99L; 0x34b0bcb5e19b48a8L; 0x391c0cb3c5c95a63L; 0x4ed8aa4ae3418acbL; 0x5b9cca4f7763e373L;
       0x682e6ff3d6b2b8a3L; 0x748f82ee5defb2fcL; 0x78a5636f43172f60L; 0x84c87814a1f0ab72L; 0x8cc702081a6439ecL;
       0x90befffa23631e28L; 0xa4506cebde82bde9L; 0xbef9a3f7b2c67915L; 0xc67178f2e372532bL; 0xca273eceea26619cL;
       0xd186b8c721c0c207L; 0xeada7dd6cde0eb1eL; 0xf57d4f7fee6ed178L; 0x06f067aa72176fbaL; 0x0a637dc5a2c898a6L;
       0x113f9804bef90daeL; 0x1b710b35131c471bL; 0x28db77f523047d84L; 0x32caab7b40c72493L; 0x3c9ebe0a15c9bebcL;
       0x431d67c49c100d4cL; 0x4cc5d4becb3e42b6L; 0x597f299cfc657e2aL; 0x5fcb6fab3ad6faecL; 0x6c44198c4a475817L |]|};
    e "Nl_rt.Sha512.raw" [ "Nl_rt.Sha512.k" ]
      {|  let raw (s : string) : string =
    let ( +% ) = Stdlib.Int64.add and ( ^% ) = Stdlib.Int64.logxor and ( &% ) = Stdlib.Int64.logand in
    let shr = Stdlib.Int64.shift_right_logical in
    let rotr x n = Stdlib.Int64.logor (shr x n) (Stdlib.Int64.shift_left x (64 - n)) in
    let len = Stdlib.String.length s in
    let padded = (len + 17 + 127) / 128 * 128 in
    let b = Stdlib.Bytes.make padded '\000' in
    Stdlib.Bytes.blit_string s 0 b 0 len;
    Stdlib.Bytes.set b len '\x80';
    let byte_of (x : int64) n = Stdlib.Char.chr (Stdlib.Int64.to_int (shr x n &% 0xFFL)) in
    let put_word o (x : int64) =
      for i = 0 to 7 do
        Stdlib.Bytes.set b (o + i) (byte_of x (56 - (8 * i)))
      done
    in
    put_word (padded - 16) (shr (Stdlib.Int64.of_int len) 61);
    put_word (padded - 8) (Stdlib.Int64.shift_left (Stdlib.Int64.of_int len) 3);
    let get_word o =
      let rec go j acc =
        if j = 8 then acc
        else
          go (j + 1)
            (Stdlib.Int64.logor (Stdlib.Int64.shift_left acc 8)
               (Stdlib.Int64.of_int (Stdlib.Char.code (Stdlib.Bytes.get b (o + j)))))
      in
      go 0 0L
    in
    let h =
      [| 0x6a09e667f3bcc908L; 0xbb67ae8584caa73bL; 0x3c6ef372fe94f82bL; 0xa54ff53a5f1d36f1L; 0x510e527fade682d1L;
         0x9b05688c2b3e6c1fL; 0x1f83d9abfb41bd6bL; 0x5be0cd19137e2179L |]
    in
    let w = Stdlib.Array.make 80 0L in
    let v = Stdlib.Array.make 8 0L in
    for blk = 0 to (padded / 128) - 1 do
      for t = 0 to 15 do
        w.(t) <- get_word ((blk * 128) + (t * 8))
      done;
      for t = 16 to 79 do
        let x = w.(t - 15) and y = w.(t - 2) in
        let s0 = rotr x 1 ^% rotr x 8 ^% shr x 7 in
        let s1 = rotr y 19 ^% rotr y 61 ^% shr y 6 in
        w.(t) <- w.(t - 16) +% s0 +% w.(t - 7) +% s1
      done;
      Stdlib.Array.blit h 0 v 0 8;
      for t = 0 to 79 do
        let e = v.(4) and a = v.(0) in
        let ch = (e &% v.(5)) ^% (Stdlib.Int64.lognot e &% v.(6)) in
        let t1 = v.(7) +% (rotr e 14 ^% rotr e 18 ^% rotr e 41) +% ch +% k.(t) +% w.(t) in
        let maj = (a &% v.(1)) ^% (a &% v.(2)) ^% (v.(1) &% v.(2)) in
        let t2 = (rotr a 28 ^% rotr a 34 ^% rotr a 39) +% maj in
        v.(7) <- v.(6);
        v.(6) <- v.(5);
        v.(5) <- v.(4);
        v.(4) <- v.(3) +% t1;
        v.(3) <- v.(2);
        v.(2) <- v.(1);
        v.(1) <- v.(0);
        v.(0) <- t1 +% t2
      done;
      for i = 0 to 7 do
        h.(i) <- h.(i) +% v.(i)
      done
    done;
    let out = Stdlib.Bytes.create 64 in
    Stdlib.Array.iteri
      (fun i x ->
        for j = 0 to 7 do
          Stdlib.Bytes.set out ((8 * i) + j) (byte_of x (56 - (8 * j)))
        done)
      h;
    Stdlib.Bytes.to_string out|};
    e "Nl_rt.Idem.escape" []
      {|  let escape (p : string) : string =
    let b = Stdlib.Buffer.create (Stdlib.String.length p + 8) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | '\\' -> Stdlib.Buffer.add_string b "\\\\"
        | '\x1f' -> Stdlib.Buffer.add_string b "\\x1f"
        | c -> Stdlib.Buffer.add_char b c)
      p;
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Idem.of_parts" [ "Nl_rt.Sha256.hex"; "Nl_rt.Idem.escape" ]
      {|  let of_parts (parts : string list) : string = Sha256.hex (Stdlib.String.concat "\x1f" (Stdlib.string_of_int (Stdlib.List.length parts) :: Stdlib.List.map escape parts))|};
    e "Nl_rt.Idem.to_text" []
      {|  let to_text (k : string) : string = k|};
    e "Nl_rt.Idem.pp_key" []
      {|  let pp_key f (x : string) = Format.fprintf f "%S" x|};
    t "Nl_rt.Digest.t" []
      {|  type t = string|};
    e "Nl_rt.Digest.md5" [ "Nl_rt.Digest.t" ]
      {|  let md5 (s : string) : t = Stdlib.Digest.string s|};
    e "Nl_rt.Digest.sha256" [ "Nl_rt.Digest.t"; "Nl_rt.Sha256.raw" ]
      {|  let sha256 (s : string) : t = Sha256.raw s|};
    e "Nl_rt.Digest.sha512" [ "Nl_rt.Digest.t"; "Nl_rt.Sha512.raw" ]
      {|  let sha512 (s : string) : t = Sha512.raw s|};
    e "Nl_rt.Digest.to_hex" [ "Nl_rt.Digest.t"; "Nl_rt.Sha256.hex_of" ]
      {|  let to_hex (d : t) : string = Sha256.hex_of d|};
    e "Nl_rt.Digest.to_raw" [ "Nl_rt.Digest.t" ]
      {|  let to_raw (d : t) : string = d|};
    e "Nl_rt.Digest.pp_t" [ "Nl_rt.Digest.t"; "Nl_rt.Sha256.hex_of" ]
      {|  let pp_t f (x : t) = Format.fprintf f "%S" (Sha256.hex_of x)|};
    e "Nl_rt.Digest.equal_t" [ "Nl_rt.Digest.t" ]
      {|  let equal_t (a : t) (b : t) = Stdlib.String.equal a b|};
    e "Nl_rt.Digest.compare_t" [ "Nl_rt.Digest.t" ]
      {|  let compare_t (a : t) (b : t) = Stdlib.String.compare a b|};
    e "Nl_rt.Digest.hash_fold_t" [ "Nl_rt.Digest.t" ]
      {|  let hash_fold_t st (x : t) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int|};
    e "Nl_rt.Base64.alphabet" []
      {|  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"|};
    e "Nl_rt.Base64.encode" [ "Nl_rt.Base64.alphabet" ]
      {|  let encode (s : string) : string =
    let n = Stdlib.String.length s in
    let groups = (n + 2) / 3 in
    let out = Stdlib.Bytes.create (4 * groups) in
    let byte i = if i < n then Stdlib.Char.code (Stdlib.String.get s i) else 0 in
    for g = 0 to groups - 1 do
      let i = 3 * g in
      let v = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      for j = 0 to 3 do
        Stdlib.Bytes.set out ((4 * g) + j) (if j <= n - i then Stdlib.String.get alphabet ((v lsr (18 - (6 * j))) land 63) else '=')
      done
    done;
    Stdlib.Bytes.to_string out|};
    e "Nl_rt.Base64.sextet" []
      {|  let sextet (c : char) : int =
    match c with
    | 'A' .. 'Z' -> Stdlib.Char.code c - 65
    | 'a' .. 'z' -> Stdlib.Char.code c - 71
    | '0' .. '9' -> Stdlib.Char.code c + 4
    | '+' -> 62
    | '/' -> 63
    | _ -> -1|};
    e "Nl_rt.Base64.decode_opt" [ "Nl_rt.Base64.sextet" ]
      {|  let decode_opt (s : string) : string option =
    let n = Stdlib.String.length s in
    if n mod 4 <> 0 then None
    else
      let pad = if n = 0 || Stdlib.String.get s (n - 1) <> '=' then 0 else if Stdlib.String.get s (n - 2) = '=' then 2 else 1 in
      let out = Stdlib.Bytes.create ((n / 4 * 3) - pad) in
      let rec go i =
        if i >= n then Some (Stdlib.Bytes.to_string out)
        else
          let last = i + 4 = n in
          let at j = sextet (Stdlib.String.get s (i + j)) in
          let a = at 0 and b = at 1 in
          let c = if last && pad = 2 then 0 else at 2 in
          let d = if last && pad >= 1 then 0 else at 3 in
          if a < 0 || b < 0 || c < 0 || d < 0 then None
          else if last && pad = 2 && b land 15 <> 0 then None
          else if last && pad = 1 && c land 3 <> 0 then None
          else
            let w = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
            let keep = if last then 3 - pad else 3 in
            for k = 0 to keep - 1 do
              Stdlib.Bytes.set out ((i / 4 * 3) + k) (Stdlib.Char.chr ((w lsr (16 - (8 * k))) land 255))
            done;
            go (i + 4)
      in
      go 0|};
    d "Nl_rt.Outcome.t" []
      {|  type ('a, 'e) t = Done of 'a | Refused of 'e | Unknown of 'e [@@warning "-37"]|};
    e "Nl_rt.Outcome.map" [ "Nl_rt.Outcome.t" ]
      {|  let map f = function Done a -> Done (f a) | Refused e -> Refused e | Unknown e -> Unknown e|};
    e "Nl_rt.Outcome.bind" [ "Nl_rt.Outcome.t" ]
      {|  let bind o f = match o with Done a -> f a | Refused e -> Refused e | Unknown e -> Unknown e|};
    e "Nl_rt.Outcome.to_result" [ "Nl_rt.Outcome.t" ]
      {|  let to_result = function Done a -> Ok a | Refused e -> Error (`Refused e) | Unknown e -> Error (`Unknown e)|};
    t "Nl_rt.Bounded.stamp" []
      {|
type stamp = float|};
    t "Nl_rt.Bounded.policy" []
      {|type policy = Lru | Fifo [@@warning "-37"]|};
    t "Nl_rt.Bounded.added" []
      {|type added = Stored | Too_heavy [@@warning "-37"]|};
    t "Nl_rt.Bounded.pushed" []
      {|type pushed = Pushed | Full [@@warning "-37"]|};
    t "Nl_rt.Bounded.Cache.entry" []
      {|  type 'v entry = { v : 'v; w : int; tick : int; stored : float } [@@warning "-69"]|};
    t "Nl_rt.Bounded.Cache.t" [ "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.Cache.entry" ]
      {|  type ('k, 'v) t = {
    cap : int;
    policy : policy;
    weigh : 'v -> int;
    max_weight : int;
    ttl_ms : int option;
    tbl : ('k, 'v entry) Stdlib.Hashtbl.t;
    order : ('k * int) Stdlib.Queue.t;
    mutable next : int;
    mutable total : int;
  }
  [@@warning "-69"]|};
    e "Nl_rt.Bounded.Cache.make" [ "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.Cache.t" ]
      {|  let make ~cap ?(policy = Lru) ?(weight = fun _ -> 1) ?max_weight ?ttl_ms () : ('k, 'v) t =
    let cap = Stdlib.max 1 cap in
    let max_weight = match max_weight with Some m -> Stdlib.max 1 m | None -> cap in
    { cap; policy; weigh = weight; max_weight; ttl_ms; tbl = Stdlib.Hashtbl.create (Stdlib.min cap 64); order = Stdlib.Queue.create (); next = 0; total = 0 }|};
    e "Nl_rt.Bounded.Cache.expired" [ "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.Cache.entry"; "Nl_rt.Bounded.Cache.t" ]
      {|  let expired (c : ('k, 'v) t) (now : stamp) (e : 'v entry) : bool =
    match c.ttl_ms with None -> false | Some ttl -> now >= e.stored +. Stdlib.float_of_int ttl|};
    e "Nl_rt.Bounded.Cache.live" [ "Nl_rt.Bounded.Cache.entry"; "Nl_rt.Bounded.Cache.t" ]
      {|  let live (c : ('k, 'v) t) ((k, tick) : 'k * int) : 'v entry option =
    match Stdlib.Hashtbl.find_opt c.tbl k with Some e when e.tick = tick -> Some e | _ -> None|};
    e "Nl_rt.Bounded.Cache.compact" [ "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.live" ]
      {|  let compact (c : ('k, 'v) t) : unit =
    if Stdlib.Queue.length c.order > (2 * Stdlib.Hashtbl.length c.tbl) + 16 then begin
      let keep = Stdlib.Queue.create () in
      Stdlib.Queue.iter (fun item -> if Stdlib.Option.is_some (live c item) then Stdlib.Queue.push item keep) c.order;
      Stdlib.Queue.clear c.order;
      Stdlib.Queue.transfer keep c.order
    end|};
    e "Nl_rt.Bounded.Cache.enqueue" [ "Nl_rt.Bounded.Cache.entry"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.compact" ]
      {|  let enqueue (c : ('k, 'v) t) (k : 'k) (e : 'v entry) : unit =
    c.next <- c.next + 1;
    Stdlib.Hashtbl.replace c.tbl k { e with tick = c.next };
    Stdlib.Queue.push (k, c.next) c.order;
    compact c|};
    e "Nl_rt.Bounded.Cache.drop" [ "Nl_rt.Bounded.Cache.t" ]
      {|  let drop (c : ('k, 'v) t) (k : 'k) : unit =
    match Stdlib.Hashtbl.find_opt c.tbl k with
    | Some e ->
        Stdlib.Hashtbl.remove c.tbl k;
        c.total <- c.total - e.w
    | None -> ()|};
    e "Nl_rt.Bounded.Cache.find_opt" [ "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.expired"; "Nl_rt.Bounded.Cache.enqueue"; "Nl_rt.Bounded.Cache.drop" ]
      {|  let find_opt (c : ('k, 'v) t) ~(now : stamp) (k : 'k) : 'v option =
    match Stdlib.Hashtbl.find_opt c.tbl k with
    | None -> None
    | Some e when expired c now e ->
        drop c k;
        None
    | Some e ->
        if c.policy = Lru then enqueue c k e;
        Some e.v|};
    e "Nl_rt.Bounded.Cache.drop_expired_head" [ "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.expired"; "Nl_rt.Bounded.Cache.live"; "Nl_rt.Bounded.Cache.drop" ]
      {|  let rec drop_expired_head (c : ('k, 'v) t) (now : stamp) : unit =
    match Stdlib.Queue.peek_opt c.order with
    | None -> ()
    | Some ((k, _) as item) -> (
        match live c item with
        | None ->
            ignore (Stdlib.Queue.pop c.order);
            drop_expired_head c now
        | Some e when expired c now e ->
            ignore (Stdlib.Queue.pop c.order);
            drop c k;
            drop_expired_head c now
        | Some _ -> ())|};
    e "Nl_rt.Bounded.Cache.evict" [ "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.live"; "Nl_rt.Bounded.Cache.enqueue"; "Nl_rt.Bounded.Cache.drop" ]
      {|  let rec evict (c : ('k, 'v) t) (keep : 'k) ~(extra : int) ~(w : int) : unit =
    if Stdlib.Hashtbl.length c.tbl + extra > c.cap || c.total > c.max_weight - w then
      match Stdlib.Queue.take_opt c.order with
      | None -> ()
      | Some ((k, _) as item) ->
          (match live c item with
          | None -> ()
          | Some e -> if k = keep then enqueue c k e else drop c k);
          evict c keep ~extra ~w|};
    e "Nl_rt.Bounded.Cache.add" [ "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.added"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.enqueue"; "Nl_rt.Bounded.Cache.drop"; "Nl_rt.Bounded.Cache.drop_expired_head"; "Nl_rt.Bounded.Cache.evict" ]
      {|  let add (c : ('k, 'v) t) ~(now : stamp) (k : 'k) (v : 'v) : added =
    let w = Stdlib.max 0 (c.weigh v) in
    if w > c.max_weight then Too_heavy
    else begin
      drop_expired_head c now;
      (match Stdlib.Hashtbl.find_opt c.tbl k with
      | Some old when c.policy = Fifo ->
          c.total <- c.total - old.w;
          evict c k ~extra:0 ~w;
          (match Stdlib.Hashtbl.find_opt c.tbl k with
          | Some cur -> Stdlib.Hashtbl.replace c.tbl k { cur with v; w; stored = now }
          | None -> ())
      | _ ->
          drop c k;
          evict c k ~extra:1 ~w;
          enqueue c k { v; w; tick = 0; stored = now });
      c.total <- c.total + w;
      Stored
    end|};
    e "Nl_rt.Bounded.Cache.remove" [ "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.drop" ]
      {|  let remove (c : ('k, 'v) t) (k : 'k) : unit = drop c k|};
    e "Nl_rt.Bounded.Cache.length" [ "Nl_rt.Bounded.Cache.t" ]
      {|  let length (c : ('k, 'v) t) : int = Stdlib.Hashtbl.length c.tbl|};
    e "Nl_rt.Bounded.Cache.weight" [ "Nl_rt.Bounded.Cache.t" ]
      {|  let weight (c : ('k, 'v) t) : int = c.total|};
    e "Nl_rt.Bounded.Cache.sweep" [ "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.expired"; "Nl_rt.Bounded.Cache.compact" ]
      {|  let sweep (c : ('k, 'v) t) ~(now : stamp) : unit =
    if c.ttl_ms <> None then begin
      Stdlib.Hashtbl.filter_map_inplace
        (fun _ e ->
          if expired c now e then begin
            c.total <- c.total - e.w;
            None
          end
          else Some e)
        c.tbl;
      compact c
    end|};
    e "Nl_rt.Bounded.Cache.clear" [ "Nl_rt.Bounded.Cache.t" ]
      {|  let clear (c : ('k, 'v) t) : unit =
    Stdlib.Hashtbl.reset c.tbl;
    Stdlib.Queue.clear c.order;
    c.total <- 0|};
    t "Nl_rt.Bounded.Queue.t" []
      {|  type 'a t = { limit : int; items : 'a Stdlib.Queue.t } [@@warning "-69"]|};
    e "Nl_rt.Bounded.Queue.make" [ "Nl_rt.Bounded.Queue.t" ]
      {|  let make ~cap : 'a t = { limit = Stdlib.max 1 cap; items = Stdlib.Queue.create () }|};
    e "Nl_rt.Bounded.Queue.push" [ "Nl_rt.Bounded.pushed"; "Nl_rt.Bounded.Queue.t" ]
      {|  let push (q : 'a t) (x : 'a) : pushed =
    if Stdlib.Queue.length q.items >= q.limit then Full
    else begin
      Stdlib.Queue.push x q.items;
      Pushed
    end|};
    e "Nl_rt.Bounded.Queue.pop_opt" [ "Nl_rt.Bounded.Queue.t" ]
      {|  let pop_opt (q : 'a t) : 'a option = Stdlib.Queue.take_opt q.items|};
    e "Nl_rt.Bounded.Queue.length" [ "Nl_rt.Bounded.Queue.t" ]
      {|  let length (q : 'a t) : int = Stdlib.Queue.length q.items|};
    t "Nl_rt.Quota.t" []
      {|type t = { limit : int; left : int Stdlib.Atomic.t } [@@warning "-69"]|};
    t "Nl_rt.Quota.spent" []
      {|type spent = Spent | Exhausted [@@warning "-37"]|};
    e "Nl_rt.Quota.make" [ "Nl_rt.Quota.t" ]
      {|let make ~(limit : int) : t =
  if limit <= 0 then Stdlib.invalid_arg "Quota.make" else { limit; left = Stdlib.Atomic.make limit }|};
    e "Nl_rt.Quota.spend" [ "Nl_rt.Quota.t"; "Nl_rt.Quota.spent" ]
      {|let spend (q : t) (n : int) : spent =
  let n = Stdlib.max 0 n in
  let rec go () =
    let l = Stdlib.Atomic.get q.left in
    if n > l then Exhausted else if Stdlib.Atomic.compare_and_set q.left l (l - n) then Spent else go ()
  in
  go ()|};
    e "Nl_rt.Quota.remaining" [ "Nl_rt.Quota.t" ]
      {|let remaining (q : t) : int = Stdlib.Atomic.get q.left|};
    e "Nl_rt.Quota.limit" [ "Nl_rt.Quota.t" ]
      {|let limit (q : t) : int = q.limit|};
    e "Nl_rt.Quota.reset" [ "Nl_rt.Quota.t" ]
      {|let reset (q : t) : unit = Stdlib.Atomic.set q.left q.limit|};
    t "Nl_rt.Time.instant" [ "Nl_rt.Wide.t" ] {|  type instant = Wide.t|};
    t "Nl_rt.Time.duration" [ "Nl_rt.Wide.t" ] {|  type duration = Wide.t|};
    d "Nl_rt.Time.weekday" []
      {|  type weekday = Mon | Tue | Wed | Thu | Fri | Sat | Sun [@@warning "-37"]|};
    e "Nl_rt.Time.fdiv" []
      {|  let fdiv a b =
    let q = a / b in
    if a mod b <> 0 && (a < 0) <> (b < 0) then q - 1 else q|};
    e "Nl_rt.Time.fmod" [ "Nl_rt.Time.fdiv" ]
      {|  let fmod a b = a - (b * fdiv a b)|};
    e "Nl_rt.Time.days_from_civil" [ "Nl_rt.Time.fdiv" ]
      {|  let days_from_civil y m d =
    let y = if m <= 2 then y - 1 else y in
    let era = fdiv y 400 in
    let yoe = y - (era * 400) in
    let mp = if m > 2 then m - 3 else m + 9 in
    let doy = (((153 * mp) + 2) / 5) + d - 1 in
    let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
    (era * 146097) + doe - 719468|};
    e "Nl_rt.Time.civil_from_days" [ "Nl_rt.Time.fdiv" ]
      {|  let civil_from_days z =
    let z = z + 719468 in
    let era = fdiv z 146097 in
    let doe = z - (era * 146097) in
    let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
    let y = yoe + (era * 400) in
    let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
    let mp = ((5 * doy) + 2) / 153 in
    let d = doy - (((153 * mp) + 2) / 5) + 1 in
    let m = if mp < 10 then mp + 3 else mp - 9 in
    ((if m <= 2 then y + 1 else y), m, d)|};
    e "Nl_rt.Time.iso_weekday_of_days" [ "Nl_rt.Time.fmod" ]
      {|  let iso_weekday_of_days z = fmod (z + 3) 7 + 1|};
    e "Nl_rt.Time.date_weekday" [ "Nl_rt.Time.weekday"; "Nl_rt.Time.iso_weekday_of_days" ]
      {|  let date_weekday z =
    match iso_weekday_of_days z with 1 -> Mon | 2 -> Tue | 3 -> Wed | 4 -> Thu | 5 -> Fri | 6 -> Sat | _ -> Sun|};
    e "Nl_rt.Time.date_iso_weekday" [ "Nl_rt.Time.iso_weekday_of_days" ]
      {|  let date_iso_weekday z = iso_weekday_of_days z|};
    e "Nl_rt.Time.date_leap_year" []
      {|  let date_leap_year y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0|};
    e "Nl_rt.Time.date_days_in_month" [ "Nl_rt.Time.date_leap_year" ]
      {|  let date_days_in_month y m =
    match m with
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | 4 | 6 | 9 | 11 -> 30
    | 2 -> if date_leap_year y then 29 else 28
    | _ -> 0|};
    e "Nl_rt.Time.date_of_ymd" [ "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.date_days_in_month" ]
      {|  let date_of_ymd y m d =
    if y >= 0 && y <= 9999 && m >= 1 && m <= 12 && d >= 1 && d <= date_days_in_month y m then Some (days_from_civil y m d)
    else None|};
    e "Nl_rt.Time.date_year" [ "Nl_rt.Time.civil_from_days" ]
      {|  let date_year z =
    let y, _, _ = civil_from_days z in
    y|};
    e "Nl_rt.Time.date_month" [ "Nl_rt.Time.civil_from_days" ]
      {|  let date_month z =
    let _, m, _ = civil_from_days z in
    m|};
    e "Nl_rt.Time.date_day" [ "Nl_rt.Time.civil_from_days" ]
      {|  let date_day z =
    let _, _, d = civil_from_days z in
    d|};
    e "Nl_rt.Time.iso_weeks_in_year" [ "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.iso_weekday_of_days" ]
      {|  let iso_weeks_in_year y =
    let dec28 = days_from_civil y 12 28 in
    let ordinal = dec28 - days_from_civil y 1 1 + 1 in
    (ordinal - iso_weekday_of_days dec28 + 10) / 7|};
    e "Nl_rt.Time.date_iso_week" [ "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.iso_weekday_of_days"; "Nl_rt.Time.iso_weeks_in_year" ]
      {|  let date_iso_week z =
    let y, _, _ = civil_from_days z in
    let ordinal = z - days_from_civil y 1 1 + 1 in
    let w = (ordinal - iso_weekday_of_days z + 10) / 7 in
    if w < 1 then (y - 1, iso_weeks_in_year (y - 1)) else if w > iso_weeks_in_year y then (y + 1, 1) else (y, w)|};
    e "Nl_rt.Time.date_add_days" []
      {|  let date_add_days (z : int) n = z + n|};
    e "Nl_rt.Time.date_days_between" []
      {|  let date_days_between (a : int) b = b - a|};
    e "Nl_rt.Time.date_before" []
      {|  let date_before (a : int) b = a < b|};
    e "Nl_rt.Time.date_after" []
      {|  let date_after (a : int) b = a > b|};
    e "Nl_rt.Time.date_of_epoch_days" []
      {|  let date_of_epoch_days (n : int) = n|};
    e "Nl_rt.Time.date_to_epoch_days" []
      {|  let date_to_epoch_days (z : int) = z|};
    e "Nl_rt.Time.date_add_months_clamped" [ "Nl_rt.Time.fdiv"; "Nl_rt.Time.fmod"; "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.date_days_in_month" ]
      {|  let date_add_months_clamped z n =
    let y, m, d = civil_from_days z in
    let t = (y * 12) + (m - 1) + n in
    let y' = fdiv t 12 and m' = fmod t 12 + 1 in
    let dim = date_days_in_month y' m' in
    days_from_civil y' m' (if d > dim then dim else d)|};
    e "Nl_rt.Time.digits_at" []
      {|  let digits_at s pos len =
    let rec go i acc =
      if i = pos + len then acc
      else
        let c = Stdlib.String.get s i in
        if c >= '0' && c <= '9' then go (i + 1) ((acc * 10) + (Stdlib.Char.code c - 48)) else -1
    in
    go pos 0|};
    e "Nl_rt.Time.ymd_at" [ "Nl_rt.Time.date_of_ymd"; "Nl_rt.Time.digits_at" ]
      {|  let ymd_at s pos =
    if Stdlib.String.get s (pos + 4) <> '-' || Stdlib.String.get s (pos + 7) <> '-' then None
    else
      let y = digits_at s pos 4 and m = digits_at s (pos + 5) 2 and d = digits_at s (pos + 8) 2 in
      if y < 0 || m < 0 || d < 0 then None else date_of_ymd y m d|};
    e "Nl_rt.Time.frac_scale" []
      {|  let frac_scale f k =
    let r = ref f in
    for _ = k to 5 do
      r := !r * 10
    done;
    !r|};
    e "Nl_rt.Time.fraction_digits" []
      {|  let fraction_digits f =
    if f = 0 then "" else if f mod 1000 = 0 then Stdlib.Printf.sprintf ".%03d" (f / 1000) else Stdlib.Printf.sprintf ".%06d" f|};
    e "Nl_rt.Time.year_string" []
      {|  let year_string y =
    if y >= 0 && y <= 9999 then Stdlib.Printf.sprintf "%04d" y
    else Stdlib.Printf.sprintf "%c%04d" (if y < 0 then '-' else '+') (Stdlib.abs y)|};
    e "Nl_rt.Time.date_parse" [ "Nl_rt.Time.ymd_at" ]
      {|  let date_parse s = if Stdlib.String.length s = 10 then ymd_at s 0 else None|};
    e "Nl_rt.Time.date_to_string" [ "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.year_string" ]
      {|  let date_to_string z =
    let y, m, d = civil_from_days z in
    Stdlib.Printf.sprintf "%s-%02d-%02d" (year_string y) m d|};
    e "Nl_rt.Time.instant_parse" [ "Nl_rt.Time.digits_at"; "Nl_rt.Time.ymd_at"; "Nl_rt.Time.frac_scale"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.of_string" ]
      {|  let instant_parse s =
    let n = Stdlib.String.length s in
    let digit c = c >= '0' && c <= '9' in
    if n < 20 then None
    else
      match ymd_at s 0 with
      | None -> None
      | Some days ->
          let hh = digits_at s 11 2 and mi = digits_at s 14 2 and ss = digits_at s 17 2 in
          if Stdlib.String.get s 10 <> 'T' || Stdlib.String.get s 13 <> ':' || Stdlib.String.get s 16 <> ':' then None
          else if hh < 0 || hh > 23 || mi < 0 || mi > 59 || ss < 0 || ss > 59 then None
          else
            let i, frac =
              if Stdlib.String.get s 19 <> '.' then (19, 0)
              else
                let rec run j = if j < n && digit (Stdlib.String.get s j) then run (j + 1) else j in
                let j = run 20 in
                let k = j - 20 in
                if k < 1 || k > 9 then (-1, 0)
                else
                  let k6 = if k > 6 then 6 else k in
                  (j, frac_scale (digits_at s 20 k6) k6)
            in
            let off =
              if i < 0 then None
              else if i + 1 = n && Stdlib.String.get s i = 'Z' then Some 0
              else if i + 6 = n && (Stdlib.String.get s i = '+' || Stdlib.String.get s i = '-') && Stdlib.String.get s (i + 3) = ':'
              then
                let oh = digits_at s (i + 1) 2 and om = digits_at s (i + 4) 2 in
                if oh < 0 || oh > 23 || om < 0 || om > 59 then None
                else
                  let o = (oh * 3600) + (om * 60) in
                  Some (if Stdlib.String.get s i = '-' then -o else o)
              else None
            in
            match off with
            | None -> None
            | Some o ->
                let secs = Wide.add (Wide.mul (Wide.of_int days) (Wide.of_int 86400)) (Wide.of_int ((hh * 3600) + (mi * 60) + ss - o)) in
                let v = Wide.add (Wide.mul secs Wide.us_per_second) (Wide.of_int frac) in
                if Wide.compare v (Wide.of_string "-62167219200000000") < 0 || Wide.compare v (Wide.of_string "253402300800000000") >= 0 then None
                else Some v|};
    e "Nl_rt.Time.instant_to_string" [ "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.fraction_digits"; "Nl_rt.Time.year_string"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.of_int" ]
      {|  let instant_to_string us =
    let secs = Wide.fdiv us Wide.us_per_second and f = Wide.to_int (Wide.fmod us Wide.us_per_second) in
    let sod = Wide.to_int (Wide.fmod secs (Wide.of_int 86400)) in
    let y, m, d = civil_from_days (Wide.to_int (Wide.fdiv secs (Wide.of_int 86400))) in
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d:%02d%sZ" (year_string y) m d (sod / 3600) (sod / 60 mod 60) (sod mod 60)
      (fraction_digits f)|};
    e "Nl_rt.Time.instant_of_float_seconds" [ "Nl_rt.Wide.of_float_floor" ]
      {|  let instant_of_float_seconds x =
    let u = Stdlib.floor (x *. 1e6) in
    if Stdlib.Float.is_nan u || Stdlib.Float.abs u >= 4611686018427387904. then None else Some (Wide.of_float_floor u)|};
    e "Nl_rt.Time.instant_to_float_seconds" [ "Nl_rt.Wide.to_float" ]
      {|  let instant_to_float_seconds us = Wide.to_float us /. 1e6|};
    e "Nl_rt.Time.instant_epoch" [ "Nl_rt.Wide.zero" ]
      {|  let instant_epoch = Wide.zero|};
    e "Nl_rt.Time.instant_to_unix_seconds" [ "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.us_per_second" ]
      {|  let instant_to_unix_seconds us = Wide.to_int (Wide.fdiv us Wide.us_per_second)|};
    e "Nl_rt.Time.instant_to_unix_ms" [ "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.of_int" ]
      {|  let instant_to_unix_ms us = Wide.to_int (Wide.fdiv us (Wide.of_int 1000))|};
    e "Nl_rt.Time.instant_to_unix_us" [ "Nl_rt.Wide.to_int" ]
      {|  let instant_to_unix_us us = Wide.to_int us|};
    e "Nl_rt.Time.instant_of_unix_seconds" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second" ]
      {|  let instant_of_unix_seconds s = Wide.mul (Wide.of_int s) Wide.us_per_second|};
    e "Nl_rt.Time.instant_of_unix_ms" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int" ]
      {|  let instant_of_unix_ms ms = Wide.mul (Wide.of_int ms) (Wide.of_int 1000)|};
    e "Nl_rt.Time.instant_of_unix_us" [ "Nl_rt.Wide.of_int" ]
      {|  let instant_of_unix_us us = Wide.of_int us|};
    e "Nl_rt.Time.instant_diff" [ "Nl_rt.Wide.sub" ]
      {|  let instant_diff a b = Wide.sub a b|};
    e "Nl_rt.Time.instant_add" [ "Nl_rt.Wide.add" ]
      {|  let instant_add i d = Wide.add i d|};
    e "Nl_rt.Time.instant_sub" [ "Nl_rt.Wide.sub" ]
      {|  let instant_sub i d = Wide.sub i d|};
    e "Nl_rt.Time.instant_before" [ "Nl_rt.Wide.compare" ]
      {|  let instant_before a b = Wide.compare a b < 0|};
    e "Nl_rt.Time.instant_after" [ "Nl_rt.Wide.compare" ]
      {|  let instant_after a b = Wide.compare a b > 0|};
    e "Nl_rt.Time.instant_within" [ "Nl_rt.Wide.compare"; "Nl_rt.Wide.zero"; "Nl_rt.Wide.abs"; "Nl_rt.Wide.sub" ]
      {|  let instant_within a b d = Wide.compare d Wide.zero >= 0 && Wide.compare (Wide.abs (Wide.sub a b)) d <= 0|};
    e "Nl_rt.Time.instant_min" [ "Nl_rt.Wide.compare" ]
      {|  let instant_min a b = if Wide.compare a b <= 0 then a else b|};
    e "Nl_rt.Time.instant_max" [ "Nl_rt.Wide.compare" ]
      {|  let instant_max a b = if Wide.compare a b >= 0 then a else b|};
    e "Nl_rt.Time.duration_zero" [ "Nl_rt.Wide.zero" ]
      {|  let duration_zero = Wide.zero|};
    e "Nl_rt.Time.duration_of_us" [ "Nl_rt.Wide.of_int" ]
      {|  let duration_of_us n = Wide.of_int n|};
    e "Nl_rt.Time.duration_of_ms" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int" ]
      {|  let duration_of_ms n = Wide.mul (Wide.of_int n) (Wide.of_int 1000)|};
    e "Nl_rt.Time.duration_of_seconds" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second" ]
      {|  let duration_of_seconds n = Wide.mul (Wide.of_int n) Wide.us_per_second|};
    e "Nl_rt.Time.duration_of_minutes" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_minute" ]
      {|  let duration_of_minutes n = Wide.mul (Wide.of_int n) Wide.us_per_minute|};
    e "Nl_rt.Time.duration_of_hours" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_hour" ]
      {|  let duration_of_hours n = Wide.mul (Wide.of_int n) Wide.us_per_hour|};
    e "Nl_rt.Time.duration_of_days" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_day" ]
      {|  let duration_of_days n = Wide.mul (Wide.of_int n) Wide.us_per_day|};
    e "Nl_rt.Time.duration_to_us" [ "Nl_rt.Wide.to_int" ]
      {|  let duration_to_us d = Wide.to_int d|};
    e "Nl_rt.Time.duration_to_ms" [ "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.of_int" ]
      {|  let duration_to_ms d = Wide.to_int (Wide.fdiv d (Wide.of_int 1000))|};
    e "Nl_rt.Time.duration_to_seconds" [ "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.us_per_second" ]
      {|  let duration_to_seconds d = Wide.to_int (Wide.fdiv d Wide.us_per_second)|};
    e "Nl_rt.Time.duration_add" [ "Nl_rt.Wide.add" ]
      {|  let duration_add a b = Wide.add a b|};
    e "Nl_rt.Time.duration_sub" [ "Nl_rt.Wide.sub" ]
      {|  let duration_sub a b = Wide.sub a b|};
    e "Nl_rt.Time.duration_neg" [ "Nl_rt.Wide.neg" ]
      {|  let duration_neg d = Wide.neg d|};
    e "Nl_rt.Time.duration_abs" [ "Nl_rt.Wide.compare"; "Nl_rt.Wide.zero"; "Nl_rt.Wide.neg" ]
      {|  let duration_abs d = if Wide.compare d Wide.zero < 0 then Wide.neg d else d|};
    e "Nl_rt.Time.duration_scale" [ "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int" ]
      {|  let duration_scale d k = Wide.mul d (Wide.of_int k)|};
    e "Nl_rt.Time.duration_shorter" [ "Nl_rt.Wide.compare" ]
      {|  let duration_shorter a b = Wide.compare a b < 0|};
    e "Nl_rt.Time.duration_longer" [ "Nl_rt.Wide.compare" ]
      {|  let duration_longer a b = Wide.compare a b > 0|};
    e "Nl_rt.Time.duration_negative" [ "Nl_rt.Wide.compare"; "Nl_rt.Wide.zero" ]
      {|  let duration_negative d = Wide.compare d Wide.zero < 0|};
    e "Nl_rt.Time.duration_parse" [ "Nl_rt.Time.digits_at"; "Nl_rt.Time.frac_scale"; "Nl_rt.Wide.of_string"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.neg" ]
      {|  let duration_parse s =
    let n = Stdlib.String.length s in
    let digit c = c >= '0' && c <= '9' in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let p = if neg then 1 else 0 in
    if n < p + 4 || Stdlib.String.get s p <> 'P' || Stdlib.String.get s (p + 1) <> 'T' || Stdlib.String.get s (n - 1) <> 'S' then None
    else
      let rec run j = if j < n && digit (Stdlib.String.get s j) then run (j + 1) else j in
      let a = p + 2 in
      let j = run a in
      let k = j - a in
      if k = 0 || k > 13 || (k > 1 && Stdlib.String.get s a = '0') then None
      else
        let whole = Wide.of_string (Stdlib.String.sub s a k) in
        let frac =
          if j = n - 1 then Some 0
          else if Stdlib.String.get s j <> '.' then None
          else
            let m = n - 1 - (j + 1) in
            if m < 1 || m > 6 || run (j + 1) <> n - 1 then None else Some (frac_scale (digits_at s (j + 1) m) m)
        in
        match frac with
        | None -> None
        | Some f ->
            let lim = Wide.of_string "4611686018427" in
            let c = Wide.compare whole lim in
            if c > 0 || (c = 0 && f > (if neg then 387904 else 387903)) then None
            else
              let v = Wide.add (Wide.mul whole Wide.us_per_second) (Wide.of_int f) in
              Some (if neg then Wide.neg v else v)|};
    e "Nl_rt.Time.duration_to_string" [ "Nl_rt.Time.fraction_digits"; "Nl_rt.Wide.div"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.rem"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.zero"; "Nl_rt.Wide.neg"; "Nl_rt.Wide.to_string" ]
      {|  let duration_to_string d =
    let w = Wide.div d Wide.us_per_second and f = Wide.to_int (Wide.rem d Wide.us_per_second) in
    let w = if Wide.compare w Wide.zero < 0 then Wide.neg w else w and f = if f < 0 then -f else f in
    (if Wide.compare d Wide.zero < 0 then "-" else "") ^ "PT" ^ Wide.to_string w ^ fraction_digits f ^ "S"|};
    e "Nl_rt.Time.instant_pp_t" [ "Nl_rt.Time.instant_to_string" ]
      {|  let instant_pp_t f v = Format.fprintf f "%s" (instant_to_string v)|};
    e "Nl_rt.Time.instant_equal_t" [ "Nl_rt.Wide.equal" ]
      {|  let instant_equal_t a b = Wide.equal a b|};
    e "Nl_rt.Time.instant_compare_t" [ "Nl_rt.Wide.compare" ]
      {|  let instant_compare_t a b = Wide.compare a b|};
    e "Nl_rt.Time.instant_hash_fold_t" [ "Nl_rt.Wide.hash" ]
      {|  let instant_hash_fold_t st x = ((st * 31) + Wide.hash x) land max_int|};
    e "Nl_rt.Time.duration_pp_t" [ "Nl_rt.Time.duration_to_string" ]
      {|  let duration_pp_t f v = Format.fprintf f "%s" (duration_to_string v)|};
    e "Nl_rt.Time.duration_equal_t" [ "Nl_rt.Wide.equal" ]
      {|  let duration_equal_t a b = Wide.equal a b|};
    e "Nl_rt.Time.duration_compare_t" [ "Nl_rt.Wide.compare" ]
      {|  let duration_compare_t a b = Wide.compare a b|};
    e "Nl_rt.Time.duration_hash_fold_t" [ "Nl_rt.Wide.hash" ]
      {|  let duration_hash_fold_t st x = ((st * 31) + Wide.hash x) land max_int|};
    e "Nl_rt.Time.date_pp_t" [ "Nl_rt.Time.date_to_string" ]
      {|  let date_pp_t f v = Format.fprintf f "%s" (date_to_string v)|};
    e "Nl_rt.Time.date_equal_t" []
      {|  let date_equal_t (a : int) (b : int) = Stdlib.Int.equal a b|};
    e "Nl_rt.Time.date_compare_t" []
      {|  let date_compare_t (a : int) (b : int) = Stdlib.Int.compare a b|};
    e "Nl_rt.Time.date_hash_fold_t" []
      {|  let date_hash_fold_t st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int|};
    e "Nl_rt.Time.date_weekday_text" [ "Nl_rt.Time.weekday" ]
      {|  let date_weekday_text = function
    | Mon -> "Mon"
    | Tue -> "Tue"
    | Wed -> "Wed"
    | Thu -> "Thu"
    | Fri -> "Fri"
    | Sat -> "Sat"
    | Sun -> "Sun"|};
    e "Nl_rt.Time.date_weekday_rank" [ "Nl_rt.Time.weekday" ]
      {|  let date_weekday_rank = function Mon -> 1 | Tue -> 2 | Wed -> 3 | Thu -> 4 | Fri -> 5 | Sat -> 6 | Sun -> 7|};
    e "Nl_rt.Time.date_weekday_of_text" [ "Nl_rt.Time.weekday" ]
      {|  let date_weekday_of_text = function
    | "Mon" -> Some Mon
    | "Tue" -> Some Tue
    | "Wed" -> Some Wed
    | "Thu" -> Some Thu
    | "Fri" -> Some Fri
    | "Sat" -> Some Sat
    | "Sun" -> Some Sun
    | _ -> None|};
    e "Nl_rt.Time.date_pp_weekday" [ "Nl_rt.Time.date_weekday_text" ]
      {|  let date_pp_weekday f w = Format.fprintf f "%s" (date_weekday_text w)|};
    e "Nl_rt.Time.date_equal_weekday" [ "Nl_rt.Time.date_weekday_rank" ]
      {|  let date_equal_weekday a b = Stdlib.Int.equal (date_weekday_rank a) (date_weekday_rank b)|};
    e "Nl_rt.Time.date_compare_weekday" [ "Nl_rt.Time.date_weekday_rank" ]
      {|  let date_compare_weekday a b = Stdlib.Int.compare (date_weekday_rank a) (date_weekday_rank b)|};
    e "Nl_rt.Time.date_hash_fold_weekday" [ "Nl_rt.Time.date_weekday_rank" ]
      {|  let date_hash_fold_weekday st w = ((st * 31) + Stdlib.Hashtbl.hash (date_weekday_rank w)) land max_int|};
    e "Nl_rt.Time.instant_to_sql" [ "Nl_rt.Time.instant_to_string" ] {|  let instant_to_sql us = Some (instant_to_string us)|};
    e "Nl_rt.Time.instant_of_sql" [ "Nl_rt.Time.digits_at"; "Nl_rt.Time.instant_parse"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.of_string" ]
      {|  let instant_of_sql (v : string option) =
    let bad = Error "expected a timestamptz, e.g. \"2026-11-09 12:00:00+00\"" in
    match v with
    | None -> Error "null"
    | Some s -> (
        let n = Stdlib.String.length s in
        let s = if n > 19 && Stdlib.String.get s 10 = ' ' then Stdlib.String.mapi (fun i c -> if i = 10 then 'T' else c) s else s in
        let rec sign i = if i >= n then n else match Stdlib.String.get s i with '+' | '-' -> i | _ -> sign (i + 1) in
        let i = sign 19 in
        let text, extra =
          if n - i = 3 then (Some (s ^ ":00"), 0)
          else if n - i = 9 && Stdlib.String.get s (i + 6) = ':' then
            let ss = digits_at s (i + 7) 2 in
            if ss < 0 || ss > 59 then (None, 0) else (Some (Stdlib.String.sub s 0 (i + 6)), if Stdlib.String.get s i = '-' then -ss else ss)
          else (Some s, 0)
        in
        match Stdlib.Option.bind text instant_parse with
        | None -> bad
        | Some us ->
            let us = Wide.sub us (Wide.mul (Wide.of_int extra) Wide.us_per_second) in
            if Wide.compare us (Wide.of_string "-62167219200000000") < 0 || Wide.compare us (Wide.of_string "253402300800000000") >= 0 then bad
            else Ok us)|};
    e "Nl_rt.Time.date_to_sql" [ "Nl_rt.Time.date_to_string" ] {|  let date_to_sql d = Some (date_to_string d)|};
    e "Nl_rt.Time.date_of_sql" [ "Nl_rt.Time.date_parse" ]
      {|  let date_of_sql (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (match date_parse s with Some d -> Ok d | None -> Error "expected a date YYYY-MM-DD")|};
    e "Nl_rt.Time.weekday_to_sql" [ "Nl_rt.Time.date_weekday_text" ] {|  let weekday_to_sql w = Some (date_weekday_text w)|};
    e "Nl_rt.Time.weekday_of_sql" [ "Nl_rt.Time.date_weekday_of_text" ]
      {|  let weekday_of_sql (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (match date_weekday_of_text s with Some w -> Ok w | None -> Error "expected a weekday Mon..Sun")|};
    e "Nl_rt.Time.instant_t_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Time.instant_to_string" ] {|  let instant_t_to_req_json v = Json_write.string (instant_to_string v)|};
    e "Nl_rt.Time.duration_t_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Time.duration_to_string" ] {|  let duration_t_to_req_json v = Json_write.string (duration_to_string v)|};
    e "Nl_rt.Time.date_t_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Time.date_to_string" ] {|  let date_t_to_req_json v = Json_write.string (date_to_string v)|};
    e "Nl_rt.Time.date_weekday_to_req_json" [ "Nl_rt.Json_write.string"; "Nl_rt.Time.date_weekday_text" ] {|  let date_weekday_to_req_json w = Json_write.string (date_weekday_text w)|};
    d "Nl_rt.Time.posix_day" []
      {|  type posix_day = Mwd of int * int * int | Jul of int | Yday of int [@@warning "-37"]|};
    t "Nl_rt.Time.posix_dst" [ "Nl_rt.Time.posix_day" ]
      {|  type posix_dst = { dst_name : string; dst_off : int; start : posix_day; start_at : int; stop : posix_day; stop_at : int }
  [@@warning "-69"]|};
    t "Nl_rt.Time.posix" [ "Nl_rt.Time.posix_dst" ]
      {|  type posix = { std_name : string; std_off : int; dst : posix_dst option } [@@warning "-69"]|};
    t "Nl_rt.Time.tz" [ "Nl_rt.Time.posix"; "Nl_rt.Wide.t" ]
      {|  type tz = { name : string; trans : Wide.t array; idx : int array; offsets : int array; rule : posix option }
  [@@warning "-69"]|};
    t "Nl_rt.Time.datetime" [ "Nl_rt.Wide.t" ]
      {|  type datetime = { us : Wide.t; off : int; zone : string } [@@warning "-69"]|};
    d "Nl_rt.Time.resolved" [ "Nl_rt.Wide.t" ]
      {|  type resolved = Exact of Wide.t | Fold of Wide.t * Wide.t | Gap of Wide.t [@@warning "-37"]|};
    e "Nl_rt.Time.posix_parse" [ "Nl_rt.Time.digits_at"; "Nl_rt.Time.posix_day"; "Nl_rt.Time.posix_dst"; "Nl_rt.Time.posix" ]
      {|  let posix_parse s =
    let n = Stdlib.String.length s in
    let p = ref 0 in
    let peek () = if !p < n then Stdlib.String.get s !p else '\000' in
    let digit c = c >= '0' && c <= '9' in
    let expect c = if peek () = c then incr p else raise Stdlib.Exit in
    let num hi =
      let st = !p in
      while !p < n && !p - st < 3 && digit (peek ()) do
        incr p
      done;
      if !p = st then raise Stdlib.Exit;
      let v = digits_at s st (!p - st) in
      if v > hi then raise Stdlib.Exit else v
    in
    let two () =
      expect ':';
      if !p + 2 > n then raise Stdlib.Exit;
      let v = digits_at s !p 2 in
      if v < 0 || v > 59 then raise Stdlib.Exit;
      p := !p + 2;
      v
    in
    let signed hi =
      let neg = peek () = '-' in
      if neg || peek () = '+' then incr p;
      let h = num hi in
      let m = if peek () = ':' then two () else 0 in
      let sec = if peek () = ':' then two () else 0 in
      let v = (h * 3600) + (m * 60) + sec in
      if neg then -v else v
    in
    let name () =
      let ok c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') in
      let quoted c = ok c || digit c || c = '+' || c = '-' in
      if peek () = '<' then (
        incr p;
        let st = !p in
        while !p < n && quoted (peek ()) do
          incr p
        done;
        let k = !p - st in
        expect '>';
        if k < 3 then raise Stdlib.Exit;
        Stdlib.String.sub s st k)
      else
        let st = !p in
        while !p < n && ok (peek ()) do
          incr p
        done;
        if !p - st < 3 then raise Stdlib.Exit;
        Stdlib.String.sub s st (!p - st)
    in
    let day () =
      match peek () with
      | 'M' ->
          incr p;
          let m = num 12 in
          expect '.';
          let w = num 5 in
          expect '.';
          let d = num 6 in
          if m < 1 || w < 1 then raise Stdlib.Exit;
          Mwd (m, w, d)
      | 'J' ->
          incr p;
          let j = num 365 in
          if j < 1 then raise Stdlib.Exit;
          Jul j
      | c when digit c -> Yday (num 365)
      | _ -> raise Stdlib.Exit
    in
    let at () =
      if peek () = '/' then (
        incr p;
        signed 167)
      else 7200
    in
    match
      let std_name = name () in
      let std_off = -signed 24 in
      if !p = n then { std_name; std_off; dst = None }
      else
        let dst_name = name () in
        let dst_off = if peek () = ',' then std_off + 3600 else -signed 24 in
        expect ',';
        let start = day () in
        let start_at = at () in
        expect ',';
        let stop = day () in
        let stop_at = at () in
        if !p <> n then raise Stdlib.Exit;
        { std_name; std_off; dst = Some { dst_name; dst_off; start; start_at; stop; stop_at } }
    with
    | r -> Some r
    | exception Stdlib.Exit -> None|};
    e "Nl_rt.Time.posix_rule_day" [ "Nl_rt.Time.posix_day" ]
      {|  let posix_rule_day jan1 leap d =
    match d with
    | Mwd (m, w, wd) ->
        let first = jan1 + if m <= 2 then 31 * (m - 1) else ((((153 * (m - 3)) + 2) / 5) + 59 + leap) in
        let r = (first + 4) mod 7 in
        let k = wd - if r < 0 then r + 7 else r in
        let day = first + (if k < 0 then k + 7 else k) + (7 * (w - 1)) in
        let dim = if m = 2 then 28 + leap else 30 + ((m + (m lsr 3)) land 1) in
        if day >= first + dim then day - 7 else day
    | Jul j -> jan1 + j - 1 + if j >= 60 then leap else 0
    | Yday k -> jan1 + k|};
    e "Nl_rt.Time.posix_edge" [ "Nl_rt.Time.posix_dst"; "Nl_rt.Time.posix"; "Nl_rt.Time.posix_rule_day"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int" ]
      {|  let posix_edge r d jan1 leap start =
    let secs day at = Wide.add (Wide.mul (Wide.of_int day) (Wide.of_int 86400)) (Wide.of_int at) in
    if start then secs (posix_rule_day jan1 leap d.start) (d.start_at - r.std_off)
    else secs (posix_rule_day jan1 leap d.stop) (d.stop_at - d.dst_off)|};
    e "Nl_rt.Time.posix_offset_at" [ "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.date_leap_year"; "Nl_rt.Time.date_year"; "Nl_rt.Time.posix_dst"; "Nl_rt.Time.posix"; "Nl_rt.Time.posix_edge"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.add"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.min_int" ]
      {|  let posix_offset_at r us =
    match r.dst with
    | None -> r.std_off
    | Some d ->
        let secs = Wide.fdiv us Wide.us_per_second in
        let y = date_year (Wide.to_int (Wide.fdiv (Wide.add secs (Wide.of_int r.std_off)) (Wide.of_int 86400))) in
        let le a b = Wide.compare a b <= 0 in
        let rec go k last bt bo =
          if k = last then bo
          else
            let start = k land 1 = 0 and yy = y - 1 + (k / 2) in
            let t = posix_edge r d (days_from_civil yy 1 1) (if date_leap_year yy then 1 else 0) start in
            if le t secs && le bt t then go (k + 1) last t (if start then d.dst_off else r.std_off) else go (k + 1) last bt bo
        in
        let jan1 = days_from_civil y 1 1 and leap = if date_leap_year y then 1 else 0 in
        let lo = Wide.add (Wide.mul (Wide.of_int jan1) (Wide.of_int 86400)) (Wide.of_int 720_000)
        and hi = Wide.sub (Wide.mul (Wide.of_int (jan1 + 365 + leap)) (Wide.of_int 86400)) (Wide.of_int 720_000) in
        if not (le lo secs && le secs hi) then go 0 6 Wide.min_int r.std_off
        else
          let s = posix_edge r d jan1 leap true and e = posix_edge r d jan1 leap false in
          if le e secs && le s e && le lo e then r.std_off
          else if le s secs && (not (le e secs) || not (le s e)) && le lo s then d.dst_off
          else go 0 4 Wide.min_int r.std_off|};
    e "Nl_rt.Time.offset_string" []
      {|  let offset_string off =
    let a = if off < 0 then -off else off in
    let sec = a mod 60 in
    Stdlib.Printf.sprintf "%c%02d:%02d%s" (if off < 0 then '-' else '+') (a / 3600) (a / 60 mod 60)
      (if sec = 0 then "" else Stdlib.Printf.sprintf ":%02d" sec)|};
    e "Nl_rt.Time.tz_utc_zone" [ "Nl_rt.Time.tz" ]
      {|  let tz_utc_zone = { name = "UTC"; trans = [||]; idx = [||]; offsets = [| 0 |]; rule = None }|};
    e "Nl_rt.Time.tz_fixed" [ "Nl_rt.Time.tz"; "Nl_rt.Time.offset_string" ]
      {|  let tz_fixed s =
    if s < -86340 || s > 86340 then None
    else Some { name = offset_string s; trans = [||]; idx = [||]; offsets = [| s |]; rule = None }|};
    e "Nl_rt.Time.tz_of_posix" [ "Nl_rt.Time.posix"; "Nl_rt.Time.tz"; "Nl_rt.Time.posix_parse" ]
      {|  let tz_of_posix s =
    match posix_parse s with
    | None -> None
    | Some r -> Some { name = s; trans = [||]; idx = [||]; offsets = [| r.std_off |]; rule = Some r }|};
    e "Nl_rt.Time.tzif_header" []
      {|  let tzif_header s pos =
    if pos + 44 > Stdlib.String.length s || Stdlib.String.sub s pos 4 <> "TZif" then None
    else
      let v = Stdlib.String.get s (pos + 4) in
      let c k = Stdlib.Int32.to_int (Stdlib.String.get_int32_be s (pos + 20 + (4 * k))) in
      let cs = Stdlib.Array.init 6 c in
      if (v <> '\000' && v <> '2' && v <> '3' && v <> '4') || Stdlib.Array.exists (fun k -> k < 0 || k > 1_000_000) cs then None
      else if cs.(4) < 1 || cs.(5) < 1 || (cs.(0) <> 0 && cs.(0) <> cs.(4)) || (cs.(1) <> 0 && cs.(1) <> cs.(4)) then None
      else Some (v, cs)|};
    e "Nl_rt.Time.tzif_block_length" []
      {|  let tzif_block_length cs ts = (cs.(3) * ts) + cs.(3) + (cs.(4) * 6) + cs.(5) + (cs.(2) * (ts + 4)) + cs.(1) + cs.(0)|};
    e "Nl_rt.Time.tzif_block" [ "Nl_rt.Time.tzif_block_length"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second" ]
      {|  let tzif_block s pos cs ts =
    let timecnt = cs.(3) and typecnt = cs.(4) and charcnt = cs.(5) in
    if cs.(2) <> 0 || pos + tzif_block_length cs ts > Stdlib.String.length s then None
    else
      let raw i =
        if ts = 8 then Stdlib.String.get_int64_be s (pos + (8 * i)) else Stdlib.Int64.of_int32 (Stdlib.String.get_int32_be s (pos + (4 * i)))
      in
      let lim = 4611686018427L in
      let us i =
        let x = raw i in
        let x =
          if Stdlib.Int64.compare x (Stdlib.Int64.neg lim) < 0 then Stdlib.Int64.neg lim else if Stdlib.Int64.compare x lim > 0 then lim else x
        in
        let hi = Stdlib.Int64.to_int (Stdlib.Int64.shift_right x 20) and lo = Stdlib.Int64.to_int (Stdlib.Int64.logand x 0xFFFFFL) in
        Wide.mul (Wide.add (Wide.mul (Wide.of_int hi) (Wide.of_int 1048576)) (Wide.of_int lo)) Wide.us_per_second
      in
      let ip = pos + (timecnt * ts) in
      let tp = ip + timecnt in
      let ascending = ref true in
      for i = 1 to timecnt - 1 do
        if Stdlib.Int64.compare (raw (i - 1)) (raw i) >= 0 then ascending := false
      done;
      let idx = Stdlib.Array.init timecnt (fun i -> Stdlib.Char.code (Stdlib.String.get s (ip + i))) in
      let offsets = Stdlib.Array.init typecnt (fun k -> Stdlib.Int32.to_int (Stdlib.String.get_int32_be s (tp + (6 * k)))) in
      let types_ok =
        Stdlib.Array.for_all (fun k -> k < typecnt) idx
        && Stdlib.Array.for_all (fun o -> o >= -89999 && o <= 93599) offsets
        && Stdlib.List.for_all
             (fun k -> Stdlib.Char.code (Stdlib.String.get s (tp + (6 * k) + 4)) <= 1 && Stdlib.Char.code (Stdlib.String.get s (tp + (6 * k) + 5)) < charcnt)
             (Stdlib.List.init typecnt Stdlib.Fun.id)
      in
      if !ascending && types_ok then Some (Stdlib.Array.init timecnt us, idx, offsets) else None|};
    e "Nl_rt.Time.tz_of_tzif" [ "Nl_rt.Time.tz"; "Nl_rt.Time.posix_parse"; "Nl_rt.Time.tzif_header"; "Nl_rt.Time.tzif_block_length"; "Nl_rt.Time.tzif_block" ]
      {|  let tz_of_tzif name s =
    let n = Stdlib.String.length s in
    match tzif_header s 0 with
    | None -> None
    | Some ('\000', cs) -> (
        if 44 + tzif_block_length cs 4 <> n then None
        else match tzif_block s 44 cs 4 with None -> None | Some (trans, idx, offsets) -> Some { name; trans; idx; offsets; rule = None })
    | Some (_, cs1) -> (
        let p2 = 44 + tzif_block_length cs1 4 in
        match tzif_header s p2 with
        | None | Some ('\000', _) -> None
        | Some (_, cs) -> (
            let f = p2 + 44 + tzif_block_length cs 8 in
            if f >= n - 1 || Stdlib.String.get s f <> '\n' || Stdlib.String.get s (n - 1) <> '\n' then None
            else
              let footer = Stdlib.String.sub s (f + 1) (n - f - 2) in
              let rule = if footer = "" then Some None else Stdlib.Option.map Stdlib.Option.some (posix_parse footer) in
              match (Stdlib.String.contains footer '\n', rule, tzif_block s (p2 + 44) cs 8) with
              | false, Some rule, Some (trans, idx, offsets) -> Some { name; trans; idx; offsets; rule }
              | _ -> None))|};
    e "Nl_rt.Time.tz_name" [ "Nl_rt.Time.tz" ]
      {|  let tz_name z = z.name|};
    e "Nl_rt.Time.tz_pp_t" [ "Nl_rt.Time.tz" ]
      {|  let tz_pp_t f z = Format.fprintf f "%s" z.name|};
    e "Nl_rt.Time.tz_offset_at" [ "Nl_rt.Time.tz"; "Nl_rt.Time.posix_offset_at"; "Nl_rt.Wide.compare" ]
      {|  let tz_offset_at z us =
    let n = Stdlib.Array.length z.trans in
    if n = 0 || Wide.compare us z.trans.(n - 1) > 0 then
      match z.rule with Some r -> posix_offset_at r us | None -> if n = 0 then z.offsets.(0) else z.offsets.(z.idx.(n - 1))
    else if Wide.compare us z.trans.(0) < 0 then z.offsets.(0)
    else
      let rec go lo hi =
        if hi - lo <= 1 then lo
        else
          let mid = (lo + hi) / 2 in
          if Wide.compare z.trans.(mid) us <= 0 then go mid hi else go lo mid
      in
      z.offsets.(z.idx.(go 0 n))|};
    e "Nl_rt.Time.datetime_in_zone" [ "Nl_rt.Time.tz"; "Nl_rt.Time.datetime"; "Nl_rt.Time.tz_offset_at" ]
      {|  let datetime_in_zone z us = { us; off = tz_offset_at z us; zone = z.name }|};
    e "Nl_rt.Time.datetime_in_utc" [ "Nl_rt.Time.datetime" ]
      {|  let datetime_in_utc us = { us; off = 0; zone = "UTC" }|};
    e "Nl_rt.Time.datetime_instant" [ "Nl_rt.Time.datetime" ]
      {|  let datetime_instant d = d.us|};
    e "Nl_rt.Time.datetime_wall" [ "Nl_rt.Time.datetime"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second" ]
      {|  let datetime_wall d = Wide.add d.us (Wide.mul (Wide.of_int d.off) Wide.us_per_second)|};
    e "Nl_rt.Time.datetime_date" [ "Nl_rt.Time.datetime_wall"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.us_per_day" ]
      {|  let datetime_date d = Wide.to_int (Wide.fdiv (datetime_wall d) Wide.us_per_day)|};
    e "Nl_rt.Time.datetime_year" [ "Nl_rt.Time.date_year"; "Nl_rt.Time.datetime_date" ]
      {|  let datetime_year d = date_year (datetime_date d)|};
    e "Nl_rt.Time.datetime_month" [ "Nl_rt.Time.date_month"; "Nl_rt.Time.datetime_date" ]
      {|  let datetime_month d = date_month (datetime_date d)|};
    e "Nl_rt.Time.datetime_day" [ "Nl_rt.Time.date_day"; "Nl_rt.Time.datetime_date" ]
      {|  let datetime_day d = date_day (datetime_date d)|};
    e "Nl_rt.Time.datetime_hour" [ "Nl_rt.Time.datetime_wall"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.div"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.us_per_day"; "Nl_rt.Wide.us_per_hour" ]
      {|  let datetime_hour d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_day) Wide.us_per_hour)|};
    e "Nl_rt.Time.datetime_minute" [ "Nl_rt.Time.datetime_wall"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.div"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.us_per_hour"; "Nl_rt.Wide.us_per_minute" ]
      {|  let datetime_minute d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_hour) Wide.us_per_minute)|};
    e "Nl_rt.Time.datetime_second" [ "Nl_rt.Time.datetime_wall"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.div"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.us_per_minute"; "Nl_rt.Wide.us_per_second" ]
      {|  let datetime_second d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_minute) Wide.us_per_second)|};
    e "Nl_rt.Time.datetime_micro" [ "Nl_rt.Time.datetime_wall"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.us_per_second" ]
      {|  let datetime_micro d = Wide.to_int (Wide.fmod (datetime_wall d) Wide.us_per_second)|};
    e "Nl_rt.Time.datetime_weekday" [ "Nl_rt.Time.date_weekday"; "Nl_rt.Time.datetime_date" ]
      {|  let datetime_weekday d = date_weekday (datetime_date d)|};
    e "Nl_rt.Time.datetime_offset" [ "Nl_rt.Time.datetime"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second" ]
      {|  let datetime_offset d = Wide.mul (Wide.of_int d.off) Wide.us_per_second|};
    e "Nl_rt.Time.datetime_zone_name" [ "Nl_rt.Time.datetime" ]
      {|  let datetime_zone_name d = d.zone|};
    e "Nl_rt.Time.datetime_of_civil" [ "Nl_rt.Time.resolved"; "Nl_rt.Time.tz_offset_at"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.add"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.us_per_day"; "Nl_rt.Wide.compare" ]
      {|  let datetime_of_civil z date h m sec =
    if h < 0 || h > 23 || m < 0 || m > 59 || sec < 0 || sec > 59 then None
    else
      let w = Wide.mul (Wide.add (Wide.mul (Wide.of_int date) (Wide.of_int 86400)) (Wide.of_int ((h * 3600) + (m * 60) + sec))) Wide.us_per_second in
      let o1 = tz_offset_at z (Wide.sub w Wide.us_per_day) and o2 = tz_offset_at z (Wide.add w Wide.us_per_day) in
      let at o = Wide.sub w (Wide.mul (Wide.of_int o) Wide.us_per_second) in
      let cand o = if tz_offset_at z (at o) = o then [ at o ] else [] in
      match Stdlib.List.sort_uniq Wide.compare (if o1 = o2 then cand o1 else cand o1 @ cand o2) with
      | [ i ] -> Some (Exact i)
      | a :: b :: _ -> Some (Fold (a, b))
      | [] -> Some (Gap (at o1))|};
    e "Nl_rt.Time.datetime_earliest" [ "Nl_rt.Time.resolved" ]
      {|  let datetime_earliest r = match r with Exact i -> i | Fold (a, _) -> a | Gap i -> i|};
    e "Nl_rt.Time.tz_transition_in" [ "Nl_rt.Time.tz_offset_at"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.one"; "Nl_rt.Wide.add"; "Nl_rt.Wide.div"; "Nl_rt.Wide.of_int" ]
      {|  let tz_transition_in z lo hi =
    let o = tz_offset_at z lo in
    let rec go lo hi =
      if Wide.compare (Wide.sub hi lo) Wide.one <= 0 then hi
      else
        let mid = Wide.add lo (Wide.div (Wide.sub hi lo) (Wide.of_int 2)) in
        if tz_offset_at z mid = o then go mid hi else go lo mid
    in
    go lo hi|};
    e "Nl_rt.Time.datetime_start_of_day" [ "Nl_rt.Time.resolved"; "Nl_rt.Time.tz_offset_at"; "Nl_rt.Time.datetime_of_civil"; "Nl_rt.Time.datetime_earliest"; "Nl_rt.Time.tz_transition_in"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.us_per_day"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int" ]
      {|  let datetime_start_of_day z date =
    match datetime_of_civil z date 0 0 0 with
    | Some (Gap i) ->
        let lo = Wide.sub i Wide.us_per_day in
        if tz_offset_at z lo = tz_offset_at z i then i else tz_transition_in z lo i
    | Some r -> datetime_earliest r
    | None -> Wide.mul (Wide.of_int date) Wide.us_per_day|};
    e "Nl_rt.Time.datetime_next_date_change" [ "Nl_rt.Time.tz_offset_at"; "Nl_rt.Time.tz_transition_in"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_day"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.add"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv" ]
      {|  let rec datetime_next_date_change z cur d =
    let o = tz_offset_at z cur in
    let m = Wide.sub (Wide.mul (Wide.of_int (d + 1)) Wide.us_per_day) (Wide.mul (Wide.of_int o) Wide.us_per_second) in
    if tz_offset_at z m = o then m
    else
      let t = tz_transition_in z cur m in
      let local = Wide.add t (Wide.mul (Wide.of_int (tz_offset_at z t)) Wide.us_per_second) in
      if Wide.to_int (Wide.fdiv local Wide.us_per_day) <> d then t else datetime_next_date_change z t d|};
    e "Nl_rt.Time.datetime_split_days" [ "Nl_rt.Time.tz_offset_at"; "Nl_rt.Time.datetime_next_date_change"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.add"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.us_per_day"; "Nl_rt.Wide.sub" ]
      {|  let datetime_split_days z from till =
    let rec go cur acc =
      if Wide.compare cur till >= 0 then Stdlib.List.rev acc
      else
        let d = Wide.to_int (Wide.fdiv (Wide.add cur (Wide.mul (Wide.of_int (tz_offset_at z cur)) Wide.us_per_second)) Wide.us_per_day) in
        let next = datetime_next_date_change z cur d in
        let stop = if Wide.compare next till < 0 then next else till in
        go stop ((d, Wide.sub stop cur) :: acc)
    in
    go from []|};
    e "Nl_rt.Time.datetime_to_rfc3339" [ "Nl_rt.Time.fraction_digits"; "Nl_rt.Time.year_string"; "Nl_rt.Time.datetime"; "Nl_rt.Time.offset_string"; "Nl_rt.Time.datetime_year"; "Nl_rt.Time.datetime_month"; "Nl_rt.Time.datetime_day"; "Nl_rt.Time.datetime_hour"; "Nl_rt.Time.datetime_minute"; "Nl_rt.Time.datetime_second"; "Nl_rt.Time.datetime_micro" ]
      {|  let datetime_to_rfc3339 d =
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d:%02d%s%s" (year_string (datetime_year d)) (datetime_month d) (datetime_day d)
      (datetime_hour d) (datetime_minute d) (datetime_second d) (fraction_digits (datetime_micro d))
      (if d.off = 0 && d.zone = "UTC" then "Z" else offset_string d.off)|};
    e "Nl_rt.Time.datetime_to_basic" [ "Nl_rt.Time.year_string"; "Nl_rt.Time.datetime"; "Nl_rt.Time.datetime_in_utc"; "Nl_rt.Time.datetime_year"; "Nl_rt.Time.datetime_month"; "Nl_rt.Time.datetime_day"; "Nl_rt.Time.datetime_hour"; "Nl_rt.Time.datetime_minute"; "Nl_rt.Time.datetime_second" ]
      {|  let datetime_to_basic d =
    let u = datetime_in_utc d.us in
    Stdlib.Printf.sprintf "%s%02d%02dT%02d%02d%02dZ" (year_string (datetime_year u)) (datetime_month u) (datetime_day u)
      (datetime_hour u) (datetime_minute u) (datetime_second u)|};
    e "Nl_rt.Time.datetime_to_local_input" [ "Nl_rt.Time.year_string"; "Nl_rt.Time.datetime_year"; "Nl_rt.Time.datetime_month"; "Nl_rt.Time.datetime_day"; "Nl_rt.Time.datetime_hour"; "Nl_rt.Time.datetime_minute"; "Nl_rt.Time.datetime_second" ]
      {|  let datetime_to_local_input d =
    let sec = datetime_second d in
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d%s" (year_string (datetime_year d)) (datetime_month d) (datetime_day d)
      (datetime_hour d) (datetime_minute d) (if sec = 0 then "" else Stdlib.Printf.sprintf ":%02d" sec)|};
    e "Nl_rt.Time.datetime_of_local_input" [ "Nl_rt.Time.digits_at"; "Nl_rt.Time.ymd_at"; "Nl_rt.Time.datetime_of_civil" ]
      {|  let datetime_of_local_input z s =
    let n = Stdlib.String.length s in
    if (n <> 16 && n <> 19) || Stdlib.String.get s 10 <> 'T' || Stdlib.String.get s 13 <> ':' || (n = 19 && Stdlib.String.get s 16 <> ':')
    then None
    else
      match ymd_at s 0 with
      | None -> None
      | Some date ->
          let h = digits_at s 11 2 and m = digits_at s 14 2 and sec = if n = 19 then digits_at s 17 2 else 0 in
          datetime_of_civil z date h m sec|};
    e "Nl_rt.Time.datetime_pp_t" [ "Nl_rt.Time.datetime"; "Nl_rt.Time.datetime_to_rfc3339" ]
      {|  let datetime_pp_t f d = Format.fprintf f "%s[%s]" (datetime_to_rfc3339 d) d.zone|};
    e "Nl_rt.Time.datetime_equal_t" [ "Nl_rt.Time.datetime"; "Nl_rt.Wide.equal" ]
      {|  let datetime_equal_t a b = Wide.equal a.us b.us && Stdlib.String.equal a.zone b.zone|};
    e "Nl_rt.Time.datetime_compare_t" [ "Nl_rt.Time.datetime"; "Nl_rt.Wide.compare" ]
      {|  let datetime_compare_t a b =
    let c = Wide.compare a.us b.us in
    if c <> 0 then c else Stdlib.String.compare a.zone b.zone|};
    e "Nl_rt.Time.datetime_hash_fold_t" [ "Nl_rt.Time.datetime"; "Nl_rt.Wide.hash" ]
      {|  let datetime_hash_fold_t st d =
    let st = ((st * 31) + Wide.hash d.us) land max_int in
    ((st * 31) + Stdlib.Hashtbl.hash d.zone) land max_int|};
    t "Nl_rt.Route_core.json" [] {|  type json = Num | Bool | Str | Raw|};
    t "Nl_rt.Route_core.shape" [ "Nl_rt.Route_core.json" ] {|  type shape = { accepts : string; json : json }|};
    t "Nl_rt.Route_core.param" [ "Nl_rt.Route_core.shape" ] {|  type 'v param = { info : shape; enc : 'v -> string; dec : string -> 'v option }|};
    t "Nl_rt.Route_core.field" [ "Nl_rt.Route_core.shape" ] {|  type field = { name : string; wire : string; is_list : bool; shape : shape }|};
    t "Nl_rt.Route_core.params" [ "Nl_rt.Route_core.field" ]
      {|  type 'p params = { fields : field list; encode : 'p -> (string * string list) list; decode : (string -> string list) -> ('p, string) result }|};
    t "Nl_rt.Route_core.code" []
      {|  type code = Bad_params | No_route | Method_not_allowed | Unsupported_media | Server_error|};
    e "Nl_rt.Route_core.int_of_text" []
      {|  let int_of_text s =
    let n = Stdlib.String.length s in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let d = if neg then 1 else 0 in
    let k = n - d in
    let digits = k >= 1 && Stdlib.String.for_all (fun c -> c >= '0' && c <= '9') (Stdlib.String.sub s d k) in
    if (not digits) || k > 10 || (k > 1 && Stdlib.String.get s d = '0') || (neg && k = 1 && Stdlib.String.get s d = '0') then None
    else if k = 10 && Stdlib.String.compare (Stdlib.String.sub s d 10) (if neg then "2147483648" else "2147483647") > 0 then None
    else Stdlib.int_of_string_opt s|};
    e "Nl_rt.Route_core.int_param" [ "Nl_rt.Route_core.json"; "Nl_rt.Route_core.int_of_text"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param" ]
      {|  let int_param = { info = { accepts = "int"; json = Num }; enc = Stdlib.string_of_int; dec = int_of_text }|};
    e "Nl_rt.Route_core.bool_param" [ "Nl_rt.Route_core.json"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param" ]
      {|  let bool_param =
    { info = { accepts = "bool"; json = Bool };
      enc = (fun b -> if b then "true" else "false");
      dec = (fun s -> if s = "true" then Some true else if s = "false" then Some false else None) }|};
    e "Nl_rt.Route_core.text_param" [ "Nl_rt.Route_core.json"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param" ]
      {|  let text_param = { info = { accepts = "text"; json = Str }; enc = (fun (s : string) -> s); dec = (fun (s : string) -> Some s) }|};
    e "Nl_rt.Route_core.date_param" [ "Nl_rt.Route_core.json"; "Nl_rt.Time.date_to_string"; "Nl_rt.Time.date_parse"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param" ]
      {|  let date_param = { info = { accepts = "date YYYY-MM-DD"; json = Str }; enc = Time.date_to_string; dec = Time.date_parse }|};
    e "Nl_rt.Route_core.enum_param" [ "Nl_rt.abort"; "Nl_rt.Route_core.json"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param" ]
      {|  let enum_param name (cases : (string * 'v) list) =
    { info = { accepts = name; json = Str };
      enc = (fun v -> match Stdlib.List.find_opt (fun (_, x) -> x = v) cases with Some (w, _) -> w | None -> abort "nl: Route.enum-param: value not in the case list");
      dec = (fun s -> Stdlib.List.assoc_opt s cases) }|};
    e "Nl_rt.Route_core.field" [ "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param"; "Nl_rt.Route_core.field" ] {|  let field name wire (p : 'v param) = { name; wire; is_list = false; shape = p.info }|};
    e "Nl_rt.Route_core.list_field" [ "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param"; "Nl_rt.Route_core.field" ] {|  let list_field name wire (p : 'v param) = { name; wire; is_list = true; shape = p.info }|};
    e "Nl_rt.Route_core.put" [ "Nl_rt.Route_core.param" ] {|  let put (p : 'v param) v = [ p.enc v ]|};
    e "Nl_rt.Route_core.put_list" [ "Nl_rt.Route_core.param" ] {|  let put_list (p : 'v param) vs = Stdlib.List.map p.enc vs|};
    e "Nl_rt.Route_core.expected" [ "Nl_rt.Route_core.param" ]
      {|  let expected (p : 'v param) wire = Stdlib.Printf.sprintf "%s: expected %s" wire p.info.accepts|};
    e "Nl_rt.Route_core.one" [ "Nl_rt.Route_core.param"; "Nl_rt.Route_core.expected" ]
      {|  let one (p : 'v param) wire vs =
    match vs with
    | [ s ] -> (match p.dec s with Some v -> Ok v | None -> Error (expected p wire))
    | [] -> Error (wire ^ ": missing")
    | _ -> Error (wire ^ ": repeated")|};
    e "Nl_rt.Route_core.many" [ "Nl_rt.Route_core.param"; "Nl_rt.Route_core.expected" ]
      {|  let many (p : 'v param) wire vs =
    let rec go acc = function
      | [] -> Ok (Stdlib.List.rev acc)
      | s :: rest -> (match p.dec s with Some v -> go (v :: acc) rest | None -> Error (expected p wire))
    in
    go [] vs|};
    e "Nl_rt.Route_core.json_field" [ "Nl_rt.Route_core.json"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.field" ]
      {|  let json_field name wire = { name; wire; is_list = false; shape = { accepts = "JSON"; json = Raw } }|};
    e "Nl_rt.Route_core.make" [ "Nl_rt.Route_core.field"; "Nl_rt.Route_core.params" ] {|  let make fields encode decode = { fields; encode; decode }|};
    e "Nl_rt.Route_core.encode_params" [ "Nl_rt.Route_core.params" ] {|  let encode_params (p : 'p params) v = p.encode v|};
    e "Nl_rt.Route_core.decode_params" [ "Nl_rt.Route_core.params" ] {|  let decode_params (p : 'p params) get = p.decode get|};
    e "Nl_rt.Route_core.code_text" [ "Nl_rt.Route_core.code" ]
      {|  let code_text = function
    | Bad_params -> "bad-params"
    | No_route -> "no-route"
    | Method_not_allowed -> "method-not-allowed"
    | Unsupported_media -> "unsupported-media"
    | Server_error -> "server-error"|};
    e "Nl_rt.Route_core.code_of_text" [ "Nl_rt.Route_core.code" ]
      {|  let code_of_text = function
    | "bad-params" -> Some Bad_params
    | "no-route" -> Some No_route
    | "method-not-allowed" -> Some Method_not_allowed
    | "unsupported-media" -> Some Unsupported_media
    | "server-error" -> Some Server_error
    | _ -> None|};
    e "Nl_rt.Route_core.error_json" [ "Nl_rt.Route_core.code"; "Nl_rt.Route_core.code_text"; "Nl_rt.Json_write.array"; "Nl_rt.Json_write.string" ]
      {|  let error_json code text = Json_write.array [ Json_write.string "Route-error"; Json_write.string (code_text code); Json_write.string text ]|};
    e "Nl_rt.Route_core.read_string" []
      {|  let read_string s i =
    let n = Stdlib.String.length s in
    let b = Stdlib.Buffer.create 16 in
    let hex c = match c with '0' .. '9' -> Stdlib.Char.code c - 48 | 'a' .. 'f' -> Stdlib.Char.code c - 87 | 'A' .. 'F' -> Stdlib.Char.code c - 55 | _ -> -1 in
    let hex4 j =
      if j + 4 > n then -1
      else
        let a = hex (Stdlib.String.get s j) and c = hex (Stdlib.String.get s (j + 1)) in
        let d = hex (Stdlib.String.get s (j + 2)) and e = hex (Stdlib.String.get s (j + 3)) in
        if a < 0 || c < 0 || d < 0 || e < 0 then -1 else (a lsl 12) lor (c lsl 8) lor (d lsl 4) lor e
    in
    let add u =
      let byte x = Stdlib.Buffer.add_char b (Stdlib.Char.chr x) in
      if u < 0x80 then byte u
      else if u < 0x800 then (byte (0xC0 lor (u lsr 6)); byte (0x80 lor (u land 0x3F)))
      else if u < 0x10000 then (byte (0xE0 lor (u lsr 12)); byte (0x80 lor ((u lsr 6) land 0x3F)); byte (0x80 lor (u land 0x3F)))
      else (byte (0xF0 lor (u lsr 18)); byte (0x80 lor ((u lsr 12) land 0x3F)); byte (0x80 lor ((u lsr 6) land 0x3F)); byte (0x80 lor (u land 0x3F)))
    in
    let rec go j =
      if j >= n then None
      else
        match Stdlib.String.get s j with
        | '"' -> Some (Stdlib.Buffer.contents b, j + 1)
        | '\\' when j + 1 < n -> (
            let short c = Stdlib.Buffer.add_char b c; go (j + 2) in
            match Stdlib.String.get s (j + 1) with
            | '"' -> short '"'
            | '\\' -> short '\\'
            | '/' -> short '/'
            | 'b' -> short '\b'
            | 'f' -> short '\012'
            | 'n' -> short '\n'
            | 'r' -> short '\r'
            | 't' -> short '\t'
            | 'u' ->
                let u = hex4 (j + 2) in
                if u < 0 || (u >= 0xDC00 && u <= 0xDFFF) then None
                else if u >= 0xD800 && u <= 0xDBFF then
                  if j + 12 <= n && Stdlib.String.get s (j + 6) = '\\' && Stdlib.String.get s (j + 7) = 'u' then
                    let l = hex4 (j + 8) in
                    if l >= 0xDC00 && l <= 0xDFFF then (add (0x10000 + ((u - 0xD800) lsl 10) + (l - 0xDC00)); go (j + 12)) else None
                  else None
                else (add u; go (j + 6))
            | _ -> None)
        | c when Stdlib.Char.code c < 0x20 -> None
        | c -> Stdlib.Buffer.add_char b c; go (j + 1)
    in
    if i < n && Stdlib.String.get s i = '"' then go (i + 1) else None|};
    e "Nl_rt.Route_core.error_of_json" [ "Nl_rt.Route_core.code"; "Nl_rt.Route_core.code_of_text"; "Nl_rt.Route_core.read_string" ]
      {|  let error_of_json s =
    let n = Stdlib.String.length s in
    let rec ws i = if i < n && (match Stdlib.String.get s i with ' ' | '\t' | '\n' | '\r' -> true | _ -> false) then ws (i + 1) else i in
    let lit c i = let i = ws i in if i < n && Stdlib.String.get s i = c then Some (i + 1) else None in
    let str i = read_string s (ws i) in
    let ( let* ) = Stdlib.Option.bind in
    let* i = lit '[' 0 in
    let* tag, i = str i in
    let* i = lit ',' i in
    let* c, i = str i in
    let* code = code_of_text c in
    let* i = lit ',' i in
    let* text, i = str i in
    let* i = lit ']' i in
    if tag = "Route-error" && ws i = n then Some (code, text) else None|};
    t "Nl_rt.Route_core.seg" []
      {|  type seg = Lit of string | Param of string|};
    e "Nl_rt.Route_core.lit_byte" []
      {|  let lit_byte c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true | _ -> false|};
    e "Nl_rt.Route_core.param_name" []
      {|  let param_name s =
    s <> ""
    && (match Stdlib.String.get s 0 with 'a' .. 'z' -> true | _ -> false)
    && Stdlib.String.for_all (fun c -> match c with 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) s|};
    e "Nl_rt.Route_core.clip_seg" []
      {|  let clip_seg s = if Stdlib.String.length s <= 24 then s else Stdlib.String.sub s 0 21 ^ "..."|};
    e "Nl_rt.Route_core.parse_pattern" [ "Nl_rt.Route_core.seg"; "Nl_rt.Route_core.lit_byte"; "Nl_rt.Route_core.param_name"; "Nl_rt.Route_core.clip_seg" ]
      {|  let parse_pattern s =
    let n = Stdlib.String.length s in
    if n = 0 then Error "the pattern is empty"
    else if Stdlib.String.get s 0 <> '/' then Error "a pattern starts with /"
    else if n = 1 then Ok []
    else
      let rec go acc seen parts =
        match parts with
        | [] -> Ok (Stdlib.List.rev acc)
        | "" :: _ -> Error "a pattern has no empty segment (// or a trailing /)"
        | p :: rest ->
            if Stdlib.String.get p 0 = ':' then
              let name = Stdlib.String.sub p 1 (Stdlib.String.length p - 1) in
              if not (param_name name) then Error ("`" ^ clip_seg p ^ "` is not a parameter: write :name (a-z, 0-9, -)")
              else if Stdlib.List.mem name seen then Error ("`:" ^ clip_seg name ^ "` appears twice")
              else go (Param name :: acc) (name :: seen) rest
            else if p = "." || p = ".." then Error "a pattern segment is never . or .."
            else if Stdlib.String.for_all lit_byte p then go (Lit p :: acc) seen rest
            else Error ("segment `" ^ clip_seg p ^ "` has a byte outside a-z A-Z 0-9 - . _ ~")
      in
      go [] [] (Stdlib.String.split_on_char '/' (Stdlib.String.sub s 1 (n - 1)))|};
    t "Nl_rt.Deploy.settings" []
      {|  type settings = { env_name : string; available : bool; host : string; port : int; database : string; user : string; password_env : string }
  [@@warning "-69"]|};
    t "Nl_rt.Deploy.table" [ "Nl_rt.Deploy.settings" ]
      {|  type table = { dev : settings; test : settings; staging : settings; prod : settings } [@@warning "-69"]|};
    d "Nl_rt.Deploy.selected" [ "Nl_rt.Deploy.settings" ]
      {|  type selected = Dev of settings | Test of settings | Staging of settings | Prod of settings [@@warning "-37"]|};
    d "Nl_rt.Deploy.error" []
      {|  type error = Unset | Unknown of string | Unavailable of string | Under_test of string | Password_unset of string
  [@@warning "-37"]|};
    e "Nl_rt.Deploy.make" [ "Nl_rt.Deploy.settings" ]
      {|  let make env_name ~host ~port ~database ~user ~password_env = { env_name; available = true; host; port; database; user; password_env }|};
    e "Nl_rt.Deploy.dev_settings" [ "Nl_rt.Deploy.make" ]
      {|  let dev_settings ~host ~port ~database ~user ~password_env = make "dev" ~host ~port ~database ~user ~password_env|};
    e "Nl_rt.Deploy.test_settings" [ "Nl_rt.Deploy.make" ]
      {|  let test_settings ~host ~port ~database ~user ~password_env = make "test" ~host ~port ~database ~user ~password_env|};
    e "Nl_rt.Deploy.staging_settings" [ "Nl_rt.Deploy.make" ]
      {|  let staging_settings ~host ~port ~database ~user ~password_env = make "staging" ~host ~port ~database ~user ~password_env|};
    e "Nl_rt.Deploy.prod_settings" [ "Nl_rt.Deploy.make" ]
      {|  let prod_settings ~host ~port ~database ~user ~password_env = make "prod" ~host ~port ~database ~user ~password_env|};
    e "Nl_rt.Deploy.absent" [ "Nl_rt.Deploy.settings" ]
      {|  let absent env_name = { env_name; available = false; host = ""; port = 0; database = ""; user = ""; password_env = "" }|};
    e "Nl_rt.Deploy.no_dev" [ "Nl_rt.Deploy.absent" ] {|  let no_dev = absent "dev"|};
    e "Nl_rt.Deploy.no_test" [ "Nl_rt.Deploy.absent" ] {|  let no_test = absent "test"|};
    e "Nl_rt.Deploy.no_staging" [ "Nl_rt.Deploy.absent" ] {|  let no_staging = absent "staging"|};
    e "Nl_rt.Deploy.no_prod" [ "Nl_rt.Deploy.absent" ] {|  let no_prod = absent "prod"|};
    e "Nl_rt.Deploy.make_table" [ "Nl_rt.Deploy.table" ] {|  let make_table ~dev ~test ~staging ~prod = { dev; test; staging; prod }|};
    e "Nl_rt.Deploy.env_of_string" [] {|  let env_of_string s = match s with "dev" | "test" | "staging" | "prod" -> Some s | _ -> None|};
    e "Nl_rt.Deploy.clip" []
      {|  let clip n s =
    if Stdlib.String.length s <= n then s
    else
      let rec back k = if k > 0 && Stdlib.Char.code (Stdlib.String.get s k) land 0xC0 = 0x80 then back (k - 1) else k in
      Stdlib.String.sub s 0 (back n)|};
    e "Nl_rt.Deploy.select_with" [ "Nl_rt.Deploy.table"; "Nl_rt.Deploy.selected"; "Nl_rt.Deploy.error"; "Nl_rt.Deploy.clip" ]
      {|  let select_with ~(getenv : string -> string option) ~under_test (t : table) =
    match getenv "NL_DEPLOY" with
    | None -> Error Unset
    | Some v -> (
        let pick name s arm =
          if under_test && not (Stdlib.String.equal name "test") then Error (Under_test name)
          else if s.available then Ok (arm s)
          else Error (Unavailable name)
        in
        match v with
        | "dev" -> pick "dev" t.dev (fun s -> Dev s)
        | "test" -> pick "test" t.test (fun s -> Test s)
        | "staging" -> pick "staging" t.staging (fun s -> Staging s)
        | "prod" -> pick "prod" t.prod (fun s -> Prod s)
        | _ -> Error (Unknown (clip 40 v)))|};
    e "Nl_rt.Deploy.marked" []
      {|  let marked ~(getenv : string -> string option) ~in_process =
    in_process || match getenv "NL_TEST_CHILD" with Some "1" -> true | Some _ | None -> false|};
    e "Nl_rt.Deploy.check" [ "Nl_rt.Deploy.settings"; "Nl_rt.Deploy.error" ]
      {|  let check ~(getenv : string -> string option) ~under_test (s : settings) =
    if not s.available then Error (Unavailable s.env_name)
    else if under_test && not (Stdlib.String.equal s.env_name "test") then Error (Under_test s.env_name)
    else match getenv s.password_env with None | Some "" -> Error (Password_unset s.password_env) | Some p -> Ok p|};
    e "Nl_rt.Deploy.name_of" [ "Nl_rt.Deploy.selected" ]
      {|  let name_of = function Dev _ -> "dev" | Test _ -> "test" | Staging _ -> "staging" | Prod _ -> "prod"|};
    e "Nl_rt.Deploy.host" [ "Nl_rt.Deploy.settings" ] {|  let host s = s.host|};
    e "Nl_rt.Deploy.port" [ "Nl_rt.Deploy.settings" ] {|  let port s = s.port|};
    e "Nl_rt.Deploy.database" [ "Nl_rt.Deploy.settings" ] {|  let database s = s.database|};
    e "Nl_rt.Deploy.user" [ "Nl_rt.Deploy.settings" ] {|  let user s = s.user|};
    e "Nl_rt.Deploy.password_env" [ "Nl_rt.Deploy.settings" ] {|  let password_env s = s.password_env|};
    e "Nl_rt.Deploy.pp_error" [ "Nl_rt.Deploy.error"; "Nl_rt.Pp.ctor"; "Nl_rt.Pp.string" ]
      {|  let pp_error f = function
    | Unset -> Pp.ctor f "Unset" []
    | Unknown s -> Pp.ctor f "Unknown" [ (fun f -> Pp.string f s) ]
    | Unavailable s -> Pp.ctor f "Unavailable" [ (fun f -> Pp.string f s) ]
    | Under_test s -> Pp.ctor f "Under-test" [ (fun f -> Pp.string f s) ]
    | Password_unset s -> Pp.ctor f "Password-unset" [ (fun f -> Pp.string f s) ]|};
    e "Nl_rt.Deploy.equal_error" [ "Nl_rt.Deploy.error" ] {|  let equal_error (a : error) (b : error) = a = b|};
    d "Nl_rt.Sql.token" [] {|  type token = Word of string | Quoted of string | Param of string * int * int | Positional of string | Op of string | Lit [@@warning "-37"]|};
    e "Nl_rt.Sql.is_digit" [] {|  let is_digit c = c >= '0' && c <= '9'|};
    e "Nl_rt.Sql.ident_start" [] {|  let ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c >= '\128'|};
    e "Nl_rt.Sql.ident_char" [ "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.ident_start" ] {|  let ident_char c = ident_start c || is_digit c || c = '$'|};
    e "Nl_rt.Sql.param_start" [] {|  let param_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'|};
    e "Nl_rt.Sql.param_char" [ "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.param_start" ] {|  let param_char c = param_start c || is_digit c || c = '.'|};
    e "Nl_rt.Sql.op_char" [] {|  let op_char c = Stdlib.String.contains "+-*/<>=~!@#%^&|`?" c|};
    e "Nl_rt.Sql.tokens" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.ident_start"; "Nl_rt.Sql.ident_char"; "Nl_rt.Sql.param_start"; "Nl_rt.Sql.param_char"; "Nl_rt.Sql.op_char" ]
      {|  let tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec escaped i =
      if i >= n then n
      else if at i = '\\' then escaped (i + 2)
      else if at i = '\'' then if at (i + 1) = '\'' then escaped (i + 2) else i + 1
      else escaped (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let rec closing tag i =
      let m = Stdlib.String.length tag in
      if i + m > n then n else if Stdlib.String.sub s i m = tag then i + m else closing tag (i + 1)
    in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if at i = '@' && param_start (at (i + 1)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Lit :: acc)
        else if c = '"' then
          let j = quoted '"' (i + 1) in
          go j (Quoted (Stdlib.String.sub s i (j - i)) :: acc)
        else if (c = 'e' || c = 'E') && at (i + 1) = '\'' then go (escaped (i + 2)) (Lit :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Param (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '$' && is_digit (at (i + 1)) then
          let j = run is_digit (i + 1) in
          go j (Positional (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '$' then
          let j = if ident_start (at (i + 1)) then run (fun c -> c <> '$' && ident_char c) (i + 1) else i + 1 in
          if at j = '$' then go (closing (Stdlib.String.sub s i (j + 1 - i)) (j + 1)) (Lit :: acc) else go (i + 1) (Op "$" :: acc)
        else if ident_start c then
          let j = run ident_char i in
          go j (Word (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if is_digit c then
          let num c = ident_char c || c = '.' in
          let rec digits i = if i < n && num (at i) && not ((at i = 'e' || at i = 'E') && at (i + 1) = '\'') then digits (i + 1) else i in
          go (digits i) (Lit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Op (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' then go (i + 1) acc
        else go (i + 1) (Op (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []|};
    e "Nl_rt.Sql.placeholders" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ] {|  let placeholders s = Stdlib.List.filter_map (function Param (p, i, j) -> Some (p, i, j) | _ -> None) (tokens s)|};
    e "Nl_rt.Sql.rewrite" [ "Nl_rt.Sql.placeholders" ]
      {|  let rewrite s =
    let ps = placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("$" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)|};
    e "Nl_rt.Sql.has_dollar_positional" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ] {|  let has_dollar_positional s = Stdlib.List.exists (function Positional _ -> true | _ -> false) (tokens s)|};
    e "Nl_rt.Sql.first_positional" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ] {|  let first_positional s = Stdlib.List.find_map (function Positional p -> Some p | _ -> None) (tokens s)|};
    e "Nl_rt.Sql.write_keywords" []
      {|  let write_keywords =
    [ "insert"; "update"; "delete"; "merge"; "truncate"; "create"; "alter"; "drop"; "grant"; "revoke"; "call"; "copy"; "lock";
      "vacuum"; "refresh"; "reindex"; "cluster"; "do" ]|};
    e "Nl_rt.Sql.write_keyword" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens"; "Nl_rt.Sql.write_keywords" ]
      {|  let write_keyword s =
    let rec go = function
      | [] -> None
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go rest
      | Word w :: _ when Stdlib.List.mem w write_keywords -> Some w
      | _ :: rest -> go rest
    in
    go (tokens s)|};
    e "Nl_rt.Sql.like_params" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ]
      {|  let like_params s =
    let rec operand acc = function
      | Param (p, _, _) :: rest -> more (if Stdlib.List.mem p acc then acc else p :: acc) rest
      | (Lit | Word _ | Quoted _) :: rest -> more acc rest
      | rest -> (acc, rest)
    and more acc = function
      | Op ":" :: Op ":" :: Word _ :: rest -> more acc rest
      | Op "||" :: rest -> operand acc rest
      | rest -> (acc, rest)
    in
    let rec go acc = function
      | [] -> Stdlib.List.rev acc
      | Word ("like" | "ilike") :: rest | Word "similar" :: Word "to" :: rest -> (
          match operand acc rest with
          | _, (Word "escape" :: _ as rest) -> go acc rest
          | acc, rest -> go acc rest)
      | _ :: rest -> go acc rest
    in
    go [] (tokens s)|};
    e "Nl_rt.Sql.read_head" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ]
      {|  let read_head s =
    let rec unlock = function
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          unlock rest
      | t :: rest -> t :: unlock rest
      | [] -> []
    in
    let rec split d cur acc = function
      | [] -> Stdlib.List.rev (if cur = [] then acc else Stdlib.List.rev cur :: acc)
      | Op ";" :: rest when d = 0 -> split d [] (if cur = [] then acc else Stdlib.List.rev cur :: acc) rest
      | (Op "(" as t) :: rest -> split (d + 1) (t :: cur) acc rest
      | (Op ")" as t) :: rest -> split (d - 1) (t :: cur) acc rest
      | t :: rest -> split d (t :: cur) acc rest
    in
    let dml = function Word ("insert" | "update" | "delete" | "merge") -> true | _ -> false in
    let analyze = function Word ("analyze" | "analyse") -> true | _ -> false in
    let rec into d = function
      | [] -> false
      | Op "(" :: rest -> into (d + 1) rest
      | Op ")" :: rest -> into (d - 1) rest
      | Word "into" :: _ when d = 0 -> true
      | _ :: rest -> into d rest
    in
    let rec main d = function
      | [] -> []
      | Op "(" :: rest -> main (d + 1) rest
      | Op ")" :: rest -> main (d - 1) rest
      | Word ("select" | "values" | "table" | "insert" | "update" | "delete" | "merge") :: _ as t when d = 0 -> t
      | _ :: rest -> main d rest
    in
    let rec options = function [] | Op ")" :: _ -> [] | t :: rest -> t :: options rest in
    let read st =
      let st = unlock st in
      match st with
      | Word "explain" :: Op "(" :: rest -> not (Stdlib.List.exists analyze (options rest))
      | Word "explain" :: t :: _ -> not (analyze t)
      | Word ("select" | "values" | "table" | "show") :: _ -> not (Stdlib.List.exists dml st || into 0 st)
      | Word "with" :: rest -> (
          match main 0 rest with
          | Word ("select" | "values" | "table") :: _ as m -> not (Stdlib.List.exists dml st || into 0 m)
          | _ -> false)
      | _ -> false
    in
    match split 0 [] [] (tokens s) with [] -> false | sts -> Stdlib.List.for_all read sts|};
    e "Nl_rt.Sql.statement" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens"; "Nl_rt.Sql.write_keywords"; "Nl_rt.Sql.read_head" ]
      {|  let statement s =
    let name = function Word a | Quoted a -> Some a | _ -> None in
    let target = function
      | a :: Op "." :: b :: _ when name a <> None && name b <> None -> Some (Stdlib.Option.get (name a) ^ "." ^ Stdlib.Option.get (name b))
      | a :: _ -> name a
      | [] -> None
    in
    let rec go d cte = function
      | [] -> if cte then `Write None else `Other
      | Op "(" :: rest -> go (d + 1) cte rest
      | Op ")" :: rest -> go (d - 1) cte rest
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go d cte rest
      | Word ("insert" | "update" | "delete" | "merge") :: rest when d > 0 -> go d true rest
      | Word "select" :: _ when d = 0 -> if cte then `Write None else `Other
      | Word w :: rest when d = 0 && Stdlib.List.mem w write_keywords -> (
          if cte then `Write None
          else
            match (w, rest) with
            | "insert", Word "into" :: t | "update", Word "only" :: t | "delete", Word "from" :: Word "only" :: t -> `Write (target t)
            | "update", t | "delete", Word "from" :: t -> `Write (target t)
            | _ -> `Write None)
      | _ :: rest -> go d cte rest
    in
    if read_head s then `Read else go 0 false (tokens s)|};
    e "Nl_rt.Sql.counted" [ "Nl_rt.Sql.token"; "Nl_rt.Sql.tokens" ]
      {|  let counted s =
    let rec group d = function
      | Op "(" :: rest -> group (d + 1) rest
      | Op ")" :: rest -> if d = 1 then Some rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> None
    in
    let rec ctes = function
      | (Word _ | Quoted _) :: rest -> (
          let rest = match rest with Op "(" :: _ -> group 0 rest | _ -> Some rest in
          match rest with
          | Some (Word "as" :: rest) -> (
              let rest = match rest with Word "not" :: Word "materialized" :: r | Word "materialized" :: r -> r | r -> r in
              match rest with
              | Op "(" :: _ -> (
                  match group 0 rest with Some (Op "," :: rest) -> ctes rest | Some rest -> Some rest | None -> None)
              | _ -> None)
          | _ -> None)
      | _ -> None
    in
    let rec bare d = function
      | [] -> true
      | Op "(" :: rest -> bare (d + 1) rest
      | Op ")" :: rest -> bare (d - 1) rest
      | Word "returning" :: _ when d = 0 -> false
      | _ :: rest -> bare d rest
    in
    let head = function Word ("insert" | "update" | "delete" | "merge") :: rest -> bare 0 rest | _ -> false in
    match tokens s with
    | Word "with" :: rest -> (
        let rest = match rest with Word "recursive" :: r -> r | r -> r in
        match ctes rest with Some rest -> head rest | None -> false)
    | ts -> head ts|};
    d "Nl_rt.Sql.tsql_token" [] {|  type tsql_token = Tword of string | Tname of string | Tparam of string * int * int | Tsys of string | Ttemp of string | Tgo of int * int | Top of string | Tlit [@@warning "-37"]|};
    e "Nl_rt.Sql.tsql_tokens" [ "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.ident_start"; "Nl_rt.Sql.ident_char"; "Nl_rt.Sql.param_start"; "Nl_rt.Sql.param_char"; "Nl_rt.Sql.tsql_token" ]
      {|  let tsql_tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let blank c = c = ' ' || c = '\t' || c = '\r' || c = '\012' in
    let line_alone i j =
      let rec back k = k < 0 || at k = '\n' || (blank (at k) && back (k - 1)) in
      let rec ahead k = k >= n || at k = '\n' || (at k = '-' && at (k + 1) = '-') || ((blank (at k) || is_digit (at k)) && ahead (k + 1)) in
      back (i - 1) && ahead j
    in
    let op_char c = Stdlib.String.contains "+-*/<>=~!%^&|" c in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Tlit :: acc)
        else if (c = 'n' || c = 'N') && at (i + 1) = '\'' then go (quoted '\'' (i + 2)) (Tlit :: acc)
        else if c = '"' || c = '[' then
          let j = quoted (if c = '"' then '"' else ']') (i + 1) in
          go j (Tname (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && at (i + 1) = '@' then
          let j = run ident_char (i + 2) in
          go j (Tsys (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Tparam (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '#' then
          let j = run (fun c -> c = '#' || ident_char c) (i + 1) in
          go j (Ttemp (Stdlib.String.sub s i (j - i)) :: acc)
        else if ident_start c || c = '$' then
          let j = run ident_char (i + 1) in
          let w = Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i)) in
          if w = "go" && line_alone i j then
            let k = run blank j in
            let e = run is_digit k in
            let count = if e = k then 1 else Stdlib.Option.value (Stdlib.int_of_string_opt (Stdlib.String.sub s k (e - k))) ~default:0 in
            go (run (fun c -> c <> '\n') j) (Tgo (i, count) :: acc)
          else go j (Tword w :: acc)
        else if is_digit c then go (run (fun c -> ident_char c || c = '.') i) (Tlit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Top (Stdlib.String.sub s i (j - i)) :: acc)
        else if blank c || c = '\n' then go (i + 1) acc
        else go (i + 1) (Top (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []|};
    e "Nl_rt.Sql.tsql_heads" []
      {|  let tsql_heads =
    [ "select"; "insert"; "update"; "delete"; "merge"; "with"; "declare"; "set"; "if"; "else"; "while"; "begin"; "end"; "exec"; "execute";
      "return"; "print"; "raiserror"; "throw"; "waitfor"; "goto"; "break"; "continue" ]|};
    e "Nl_rt.Sql.tsql_keywords" []
      {|  let tsql_keywords =
    [ "add"; "alter"; "backup"; "begin"; "break"; "bulk"; "checkpoint"; "close"; "commit"; "continue"; "create"; "dbcc"; "deallocate";
      "declare"; "delete"; "deny"; "drop"; "dump"; "end"; "exec"; "execute"; "fetch"; "goto"; "grant"; "if";
      "insert"; "kill"; "load"; "merge"; "open"; "print"; "raiserror"; "readtext"; "receive"; "reconfigure"; "restore"; "return"; "revert";
      "revoke"; "rollback"; "save"; "select"; "send"; "set"; "setuser"; "shutdown"; "throw"; "truncate"; "update"; "updatetext"; "use";
      "waitfor"; "while"; "with"; "writetext" ]|};
    e "Nl_rt.Sql.tsql_locals" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_heads" ]
      {|  let tsql_locals s =
    let add p acc =
      let p = Stdlib.String.lowercase_ascii p in
      if Stdlib.List.mem p acc then acc else acc @ [ p ]
    in
    let rec go decl d acc = function
      | [] -> acc
      | Tword "declare" :: Tparam (p, _, _) :: rest -> go true 0 (add p acc) rest
      | Top "(" :: rest -> go decl (d + 1) acc rest
      | Top ")" :: rest -> go decl (d - 1) acc rest
      | Top "," :: Tparam (p, _, _) :: rest when decl && d = 0 -> go decl d (add p acc) rest
      | Top ";" :: rest -> go false d acc rest
      | Tword w :: rest when d = 0 && Stdlib.List.mem w tsql_heads -> go false d acc rest
      | _ :: rest -> go decl d acc rest
    in
    go false 0 [] (tsql_tokens s)|};
    (* tsql_placeholders: `=-` lexes as one operator token, so the rule that skips an exec's named formal
       ([@name = ..], not a placeholder) tests the operator token's first character *)
    e "Nl_rt.Sql.tsql_placeholders" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_heads"; "Nl_rt.Sql.tsql_locals" ]
      {|  let tsql_placeholders s =
    let locals = tsql_locals s in
    let rec go exec acc = function
      | [] -> Stdlib.List.rev acc
      | Tword ("exec" | "execute") :: rest -> go true acc rest
      | Tword w :: rest when Stdlib.List.mem w tsql_heads -> go false acc rest
      | Top ";" :: rest -> go false acc rest
      | Tparam _ :: Top o :: rest when exec && Stdlib.String.length o > 0 && Stdlib.String.get o 0 = '=' -> go exec acc rest
      | Tparam (p, i, j) :: rest when not (Stdlib.List.mem (Stdlib.String.lowercase_ascii p) locals) -> go exec ((p, i, j) :: acc) rest
      | _ :: rest -> go exec acc rest
    in
    go false [] (tsql_tokens s)|};
    e "Nl_rt.Sql.tsql_rewrite" [ "Nl_rt.Sql.tsql_placeholders" ]
      {|  let tsql_rewrite s =
    let ps = tsql_placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("@p" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)|};
    e "Nl_rt.Sql.tsql_refusal" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens" ]
      {|  let tsql_refusal s =
    let rec go = function
      | [] -> None
      | Ttemp _ :: _ -> Some "a `#temp` table is session state a pooled connection does not keep and describe cannot read: use a table variable"
      | Tgo _ :: _ -> Some "`GO` is a client batch separator, not T-SQL: one query is one batch"
      | Tword "set" :: rest -> (
          let rec options acc = function
            | Tword w :: Top "," :: more -> options (w :: acc) more
            | Tword w :: Tword ("on" | "off") :: _ -> Some (w :: acc)
            | _ -> None
          in
          match options [] rest with
          | Some ws when Stdlib.List.mem "nocount" ws -> Some "`set nocount` hides the row counts nl reads: remove it"
          | Some ws when Stdlib.List.mem "implicit_transactions" ws || Stdlib.List.mem "ansi_defaults" ws ->
              Some
                "`set implicit_transactions` or `set ansi_defaults` leaves later writes uncommitted on a pooled connection: use `Mssql.transaction`"
          | _ -> go rest)
      | Tword "begin" :: Tword ("tran" | "transaction" | "distributed") :: _
      | Tword "save" :: Tword ("tran" | "transaction") :: _
      | Tword ("commit" | "rollback") :: _ ->
          Some "transaction control (`begin tran`, `commit`, `rollback`) in a query text: use `Mssql.transaction`"
      | _ :: rest -> go rest
    in
    go (tsql_tokens s)|};
    e "Nl_rt.Sql.tsql_kind" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_heads"; "Nl_rt.Sql.tsql_keywords"; "Nl_rt.Sql.tsql_refusal" ]
      {|  let tsql_kind s =
    match tsql_refusal s with
    | Some r -> `Refused r
    | None -> (
        let ddl = ref false and batch = ref false and count = ref 0 and head = ref "" and main = ref "" in
        let setok = ref false and source = ref false and cases = ref 0 and offset = ref false in
        let statement w =
          offset := false;
          if !head <> "with" then count := !count + 1;
          head := w;
          main := w
        in
        let rec go d = function
          | [] -> ()
          | Top ";" :: rest ->
              head := "";
              offset := false;
              go d rest
          | Top "(" :: rest -> go (d + 1) rest
          | Top ")" :: rest -> go (d - 1) rest
          | Tword "case" :: rest ->
              cases := !cases + 1;
              go d rest
          | Tword "end" :: rest when !cases > 0 ->
              cases := !cases - 1;
              go d rest
          | Tword "else" :: rest when !cases > 0 -> go d rest
          | _ :: rest when d > 0 -> go d rest
          | Tword ("union" | "except" | "intersect") :: Tword "all" :: Tword "select" :: rest
          | Tword ("union" | "except" | "intersect") :: Tword "select" :: rest ->
              go d rest
          | Tword ("create" | "alter" | "drop" | "truncate" | "grant" | "revoke" | "deny") :: rest ->
              ddl := true;
              go d rest
          | Tword "with" :: rest when !head = "" ->
              count := !count + 1;
              head := "with";
              go d rest
          | Tword "into" :: rest when !head = "select" ->
              ddl := true;
              go d rest
          | Tword ("values" | "default") :: rest ->
              source := false;
              go d rest
          | Tword "select" :: rest when !head = "insert" && !source ->
              source := false;
              go d rest
          | Tword ("select" | "insert" | "update" | "delete" | "merge" as w) :: rest ->
              if w = "update" then setok := true;
              if w = "insert" then source := true;
              if !head <> "merge" then statement w;
              go d rest
          | Tword "set" :: rest when !setok ->
              setok := false;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_heads ->
              batch := true;
              count := !count + 1;
              head := w;
              go d rest
          | Tword "offset" :: rest ->
              offset := true;
              go d rest
          | Tword ("rows" | "row") :: Tword "fetch" :: rest when !offset -> go d rest
          | Tword ("enable" | "disable") :: Tword "trigger" :: rest | Tword ("move" | "get") :: Tword "conversation" :: rest ->
              batch := true;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_keywords ->
              batch := true;
              go d rest
          | _ :: rest ->
              if !head = "" then batch := true;
              go d rest
        in
        go 0 (tsql_tokens s);
        if !ddl then `Ddl
        else if !batch || !count <> 1 then `Batch
        else match !main with "select" -> `Read | "insert" | "update" | "delete" | "merge" -> `Write | _ -> `Batch)|};
    e "Nl_rt.Sql.tsql_counted" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_kind" ]
      {|  let tsql_counted s =
    let rec output d = function
      | [] -> false
      | Top "(" :: rest -> output (d + 1) rest
      | Top ")" :: rest -> output (d - 1) rest
      | Tword "output" :: _ when d = 0 -> true
      | _ :: rest -> output d rest
    in
    tsql_kind s = `Write && not (output 0 (tsql_tokens s))|};
    e "Nl_rt.Sql.tsql_read_batch" [ "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_heads"; "Nl_rt.Sql.tsql_keywords" ]
      {|  let tsql_read_batch ~many s =
    let refuse w =
      let rec cut k = if k > 0 && Stdlib.Char.code (Stdlib.String.get w k) land 0xC0 = 0x80 then cut (k - 1) else k in
      let w = if Stdlib.String.length w > 30 then Stdlib.String.sub w 0 (cut 30) ^ "..." else w in
      Some ("`" ^ (if many then "read-flat-query" else "read-batch-query") ^ "` holds declare, set @local, select, with, if/else, begin/end: `" ^ w ^ "` is refused")
    in
    let stops =
      [ "truncate"; "waitfor"; "while"; "goto"; "raiserror"; "print"; "return"; "throw"; "open"; "fetch"; "close"; "deallocate";
        "kill"; "dbcc"; "backup"; "restore"; "bulk"; "use"; "checkpoint"; "reconfigure"; "shutdown";
        "create"; "alter"; "drop"; "grant"; "revoke"; "deny"; "output" ]
    in
    let rec group d = function
      | Top "(" :: rest -> group (d + 1) rest
      | Top ")" :: rest -> if d <= 1 then rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> []
    in
    let rec case_end d = function
      | Tword "case" :: rest -> case_end (d + 1) rest
      | Tword "end" :: rest -> if d <= 1 then rest else case_end (d - 1) rest
      | (Top "(" :: _) as ts -> case_end d (group 0 ts)
      | _ :: rest -> case_end d rest
      | [] -> []
    in
    let rec flat acc = function
      | [] -> Stdlib.List.rev acc
      | (Top "(" :: _) as ts -> flat (Tlit :: acc) (group 0 ts)
      | (Tword "case" :: _) as ts -> flat (Tlit :: acc) (case_end 0 ts)
      | t :: rest -> flat (t :: acc) rest
    in
    let boundary prev seen = function
      | Top ";" :: _ -> true
      | Tword "select" :: _ -> ( match prev with Some (Tword ("union" | "except" | "intersect" | "all")) -> false | _ -> true)
      | Tword "fetch" :: _ -> (
          match prev with Some (Tword ("rows" | "row")) when Stdlib.List.mem (Tword "offset") seen -> false | _ -> true)
      | Tword "with" :: Tlit :: _ -> false
      | Tword "with" :: Tword "ties" :: _ -> false
      | Tword ("enable" | "disable") :: Tword "trigger" :: _ | Tword ("move" | "get") :: Tword "conversation" :: _ -> true
      | Tword w :: _ -> Stdlib.List.mem w tsql_heads || Stdlib.List.mem w tsql_keywords || Stdlib.List.mem w stops
      | _ -> false
    in
    let rec until prev acc = function
      | ts when ts <> [] && boundary prev acc ts -> (Stdlib.List.rev acc, ts)
      | [] -> (Stdlib.List.rev acc, [])
      | t :: rest -> until (Some t) (t :: acc) rest
    in
    let assigns ts =
      let rec lead = function Tword ("distinct" | "all") :: r -> lead r | Tword "top" :: Tlit :: r -> lead r | r -> r in
      match lead ts with Tparam _ :: Top o :: _ -> Stdlib.String.contains o '=' | _ -> false
    in
    let rec bad_decl = function
      | Tparam _ :: Tword "as" :: Tword (("table" | "cursor") as w) :: _ | Tparam _ :: Tword (("table" | "cursor") as w) :: _ -> Some w
      | _ :: rest -> bad_decl rest
      | [] -> None
    in
    let retrievals = ref 0 and pending = ref false and blocks = ref [] in
    let rec go ts =
      let ctl = !pending || Stdlib.List.mem true !blocks in
      match ts with
      | [] -> None
      | Top ";" :: rest -> go rest
      | Tword "declare" :: rest -> (
          pending := false;
          let seg, rest = until None [] rest in
          match seg with
          | Tparam _ :: _ -> ( match bad_decl seg with Some w -> refuse w | None -> go rest)
          | _ -> if Stdlib.List.mem (Tword "cursor") seg then refuse "cursor" else refuse "declare")
      | Tword "set" :: rest -> (
          pending := false;
          match rest with
          | Tparam _ :: Top o :: _ when Stdlib.String.contains o '=' -> go (snd (until None [] rest))
          | Tword w :: _ -> refuse w
          | _ -> refuse "set")
      | Tword "select" :: rest ->
          pending := false;
          let seg, rest = until (Some (Tword "select")) [] rest in
          if Stdlib.List.mem (Tword "into") seg then refuse "into"
          else if assigns seg then go rest
          else if ctl && not many then Some "a retrieval `select` under `if`/`else` cannot be typed: move it out of the branch"
          else (
            retrievals := !retrievals + 1;
            go rest)
      | Tword "with" :: rest -> (
          match until None [] rest with _, (Tword "select" :: _ as rest) -> go rest | _ -> refuse "with")
      | Tword "if" :: rest ->
          let _, rest = until None [] rest in
          pending := true;
          go rest
      | Tword "else" :: rest ->
          pending := true;
          go rest
      | Tword "begin" :: Tword (("try" | "catch" | "dialog" | "conversation" | "distributed") as w) :: _ -> refuse w
      | Tword "begin" :: rest ->
          pending := false;
          blocks := ctl :: !blocks;
          go rest
      | Tword "end" :: Tword "conversation" :: _ -> refuse "conversation"
      | Tword "end" :: rest -> (
          match !blocks with
          | _ :: bs ->
              blocks := bs;
              go rest
          | [] -> refuse "end")
      | Tword w :: _ -> refuse w
      | Tname n :: _ -> refuse n
      | _ -> refuse "a statement that is not a keyword"
    in
    match go (flat [] (tsql_tokens s)) with
    | Some r -> Some r
    | None when many && !retrievals = 0 -> Some "`read-flat-query` needs at least one retrieval `select` (a select that sets no local)"
    | None when (not many) && !retrievals <> 1 -> Some "`read-batch-query` needs exactly one retrieval `select` (a select that sets no local)"
    | None -> None|};
    d "Nl_rt.Sql.int_width" [] {|  type int_width = I1 | I2 | I4 | I8 [@@warning "-37"]|};
    d "Nl_rt.Sql.float_width" [] {|  type float_width = F4 | F8 [@@warning "-37"]|};
    d "Nl_rt.Sql.sqltype" [ "Nl_rt.Sql.int_width"; "Nl_rt.Sql.float_width" ]
      {|  type sqltype =
    | Bit
    | Int of int_width
    | Float of float_width
    | Decimal of int * int
    | Nvarchar of int option
    | Varchar of int option
    | Guid
    | Date
    | Datetime2 of int
    | Datetimeoffset of int
    | Varbinary of int option
    | Unsupported of string
  [@@warning "-37"]|};
    e "Nl_rt.Sql.declare_params" [ "Nl_rt.Sql.sqltype" ]
      {|  let declare_params ps =
    let clip s =
      if Stdlib.String.length s <= 160 then s
      else
        let rec back i = if i > 0 && Stdlib.Char.code (Stdlib.String.get s i) land 0xC0 = 0x80 then back (i - 1) else i in
        Stdlib.String.sub s 0 (back 157) ^ "..."
    in
    let size = function None -> "max" | Some n -> Stdlib.string_of_int n in
    let decl = function
      | Bit -> Ok "bit"
      | Int I1 -> Ok "tinyint"
      | Int I2 -> Ok "smallint"
      | Int I4 -> Ok "int"
      | Int I8 -> Ok "bigint"
      | Float F4 -> Ok "real"
      | Float F8 -> Ok "float"
      | Decimal (p, s) -> Ok ("decimal(" ^ Stdlib.string_of_int p ^ "," ^ Stdlib.string_of_int s ^ ")")
      | Nvarchar n -> Ok ("nvarchar(" ^ size n ^ ")")
      | Varchar n -> Ok ("varchar(" ^ size n ^ ")")
      | Guid -> Ok "uniqueidentifier"
      | Date -> Ok "date"
      | Datetime2 n -> Ok ("datetime2(" ^ Stdlib.string_of_int n ^ ")")
      | Datetimeoffset n -> Ok ("datetimeoffset(" ^ Stdlib.string_of_int n ^ ")")
      | Varbinary n -> Ok ("varbinary(" ^ size n ^ ")")
      | Unsupported t -> Error t
    in
    let rec go k acc = function
      | [] -> Ok (Stdlib.String.concat "," (Stdlib.List.rev acc))
      | (name, t) :: rest -> (
          match decl t with
          | Ok d -> go (k + 1) (("@p" ^ Stdlib.string_of_int k ^ " " ^ d) :: acc) rest
          | Error u -> Error (clip ("parameter `" ^ name ^ "` has the type `" ^ u ^ "`, which has no SQL Server parameter type")))
    in
    go 1 [] ps|};
    t "Nl_rt.Sql.value" [] {|  type value = string option|};
    t "Nl_rt.Sql.row" [ "Nl_rt.Sql.value" ] {|  type row = (string * value) list|};
    d "Nl_rt.Sql.decode_error" [] {|  type decode_error = Missing_column of string | Null_column of string | Bad_column of string * string [@@warning "-37"]|};
    t "Nl_rt.Sql.write" [] {|  type 'c write = 'c|};
    d "Nl_rt.Sql.any_conflict" [] {|  type any_conflict = Constraint of string [@@warning "-37"]|};
    d "Nl_rt.Sql.error" [ "Nl_rt.Sql.decode_error" ]
      {|  type error = Connection of string | Query of string * string | Decode of decode_error [@@warning "-37"]|};
    d "Nl_rt.Sql.write_error" [ "Nl_rt.Sql.error" ]
      {|  type 'c write_error = Conflict of 'c | Check of string | Foreign_key of string | Not_null of string | Failed of error [@@warning "-37"]|};
    d "Nl_rt.Sql.tx_error" [ "Nl_rt.Sql.error" ] {|  type 'e tx_error = Rolled_back of 'e | Tx_failed of error [@@warning "-37"]|};
    d "Nl_rt.Sql.pooled" [ "Nl_rt.Sql.error" ] {|  type 'e pooled = Pool_error of error | Returned of 'e [@@warning "-37"]|};
    t "Nl_rt.Sql.query" [ "Nl_rt.Sql.value"; "Nl_rt.Sql.row"; "Nl_rt.Sql.decode_error"; "Nl_rt.Sql.sqltype" ]
      {|  type ('p, 'r, 'm) query = {
    text : string;
    names : string list;
    params : 'p -> (string * value) list;
    rows : row -> ('r, decode_error) result;
    conflicts : string -> 'm option;
    dialect : [ `Pg | `Mssql ];
    source : string;
    kind : [ `Read | `Write | `Batch | `Flat ];
    ptypes : (string * sqltype) list option;
  }
  [@@warning "-69"]|};
    e "Nl_rt.Sql.read_query" [ "Nl_rt.Sql.rewrite"; "Nl_rt.Sql.query" ]
      {|  let read_query text params rows : (_, _, unit) query =
    let wire, names = rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Pg; source = text; kind = `Read; ptypes = None }|};
    e "Nl_rt.Sql.write_query" [ "Nl_rt.Sql.rewrite"; "Nl_rt.Sql.write"; "Nl_rt.Sql.query" ]
      {|  let write_query text params rows conflicts : (_, _, _ write) query =
    let wire, names = rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Pg; source = text; kind = `Write; ptypes = None }|};
    e "Nl_rt.Sql.mssql_kind" [ "Nl_rt.Sql.tsql_kind" ] {|  let mssql_kind s = match tsql_kind s with `Read -> `Read | `Write -> `Write | `Batch | `Ddl | `Refused _ -> `Batch|};
    e "Nl_rt.Sql.mssql_read_query" [ "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.mssql_kind"; "Nl_rt.Sql.query" ]
      {|  let mssql_read_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = mssql_kind text; ptypes = Some ptypes }|};
    e "Nl_rt.Sql.mssql_write_query" [ "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.mssql_kind"; "Nl_rt.Sql.write"; "Nl_rt.Sql.query" ]
      {|  let mssql_write_query text params ptypes rows conflicts : (_, _, _ write) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Mssql; source = text; kind = mssql_kind text; ptypes = Some ptypes }|};
    e "Nl_rt.Sql.mssql_batch_query" [ "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.write"; "Nl_rt.Sql.query" ]
      {|  let mssql_batch_query text params ptypes rows conflicts : (_, _, _ write) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Mssql; source = text; kind = `Batch; ptypes = Some ptypes }|};
    e "Nl_rt.Sql.mssql_read_batch_query" [ "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.query" ]
      {|  let mssql_read_batch_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = `Read; ptypes = Some ptypes }|};
    e "Nl_rt.Sql.mssql_read_flat_query" [ "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.query" ]
      {|  let mssql_read_flat_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = `Flat; ptypes = Some ptypes }|};
    e "Nl_rt.Sql.no_params" [ "Nl_rt.Sql.value" ] {|  let no_params () : (string * value) list = []|};
    e "Nl_rt.Sql.no_rows" [ "Nl_rt.Sql.row"; "Nl_rt.Sql.decode_error" ] {|  let no_rows (_ : row) : (unit, decode_error) result = Ok ()|};
    e "Nl_rt.Sql.any_conflict_of_sql" [ "Nl_rt.Sql.any_conflict" ] {|  let any_conflict_of_sql s = Some (Constraint s)|};
    e "Nl_rt.Sql.text_of" [ "Nl_rt.Sql.query" ] {|  let text_of q = q.text|};
    e "Nl_rt.Sql.param_names" [ "Nl_rt.Sql.query" ] {|  let param_names q = q.names|};
    e "Nl_rt.Sql.of_int" [ "Nl_rt.Sql.value" ] {|  let of_int n : value = Some (Stdlib.string_of_int n)|};
    e "Nl_rt.Sql.of_bool" [ "Nl_rt.Sql.value" ] {|  let of_bool b : value = Some (if b then "true" else "false")|};
    e "Nl_rt.Sql.of_float" [ "Nl_rt.Sql.value" ]
      {|  let of_float f : value =
    if Stdlib.Float.is_nan f then Some "NaN"
    else if f = Stdlib.infinity then Some "Infinity"
    else if f = Stdlib.neg_infinity then Some "-Infinity"
    else
      let s = Stdlib.Printf.sprintf "%.15g" f in
      if Stdlib.float_of_string s = f then Some s
      else
        let s = Stdlib.Printf.sprintf "%.16g" f in
        if Stdlib.float_of_string s = f then Some s else Some (Stdlib.Printf.sprintf "%.17g" f)|};
    e "Nl_rt.Sql.of_string" [ "Nl_rt.Sql.value" ] {|  let of_string s : value = Some s|};
    e "Nl_rt.Sql.of_req_text" [ "Nl_rt.Sql.value" ] {|  let of_req_text (s : string) : value = Some s|};
    e "Nl_rt.Sql.null" [ "Nl_rt.Sql.value" ] {|  let null : value = None|};
    e "Nl_rt.Sql.of_option" [ "Nl_rt.Sql.null" ] {|  let of_option f = function None -> null | Some x -> f x|};
    e "Nl_rt.Sql.column_opt" [ "Nl_rt.Sql.row" ] {|  let column_opt (r : row) k = Stdlib.List.assoc_opt k r|};
    e "Nl_rt.Sql.columns" [ "Nl_rt.Sql.row" ] {|  let columns (r : row) = Stdlib.List.map fst r|};
    e "Nl_rt.Sql.is_null" [ "Nl_rt.Sql.value" ] {|  let is_null (v : value) = v = None|};
    e "Nl_rt.Sql.to_int_opt" [ "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.value" ]
      {|  let to_int_opt (v : value) =
    match v with
    | None -> None
    | Some s ->
        let n = Stdlib.String.length s in
        let start = if n > 0 && Stdlib.String.get s 0 = '-' then 1 else 0 in
        if n > start && Stdlib.String.for_all is_digit (Stdlib.String.sub s start (n - start)) then Stdlib.int_of_string_opt s
        else None|};
    e "Nl_rt.Sql.to_bool_opt" [ "Nl_rt.Sql.value" ]
      {|  let to_bool_opt (v : value) =
    match v with Some ("t" | "true") -> Some true | Some ("f" | "false") -> Some false | _ -> None|};
    e "Nl_rt.Sql.to_float_opt" [ "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.value" ]
      {|  let to_float_opt (v : value) =
    match v with
    | None -> None
    | Some "NaN" -> Some Stdlib.nan
    | Some "Infinity" -> Some Stdlib.infinity
    | Some "-Infinity" -> Some Stdlib.neg_infinity
    | Some s ->
        if s <> "" && Stdlib.String.for_all (fun c -> is_digit c || Stdlib.String.contains "+-.eE" c) s then
          Stdlib.float_of_string_opt s
        else None|};
    e "Nl_rt.Sql.to_string_opt" [ "Nl_rt.Sql.value" ] {|  let to_string_opt (v : value) = v|};
    e "Nl_rt.Sql.row_of_list" [ "Nl_rt.Sql.row" ] {|  let row_of_list (l : (string * string option) list) : row = l|};
    e "Nl_rt.Sql.escape_like" []
      {|  let escape_like s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    Stdlib.String.iter
      (fun c ->
        if c = '%' || c = '_' || c = '\\' then Stdlib.Buffer.add_char b '\\';
        Stdlib.Buffer.add_char b c)
      s;
    Stdlib.Buffer.contents b|};
    t "Nl_rt.Ui.now" []
      {|type now = float|};
    e "Nl_rt.Ui.elapsed_ms" [ "Nl_rt.Ui.now" ]
      {|let elapsed_ms (later : now) (earlier : now) : int =
  let d = later -. earlier in
  if Stdlib.Float.is_nan d || d <= 0. then 0 else if d >= 2147483647. then 2147483647 else Stdlib.Float.to_int d|};
    e "Nl_rt.Ui.now_to_string" [ "Nl_rt.Ui.now" ]
      {|let now_to_string (t : now) : string =
  let t = if Stdlib.Float.is_nan t then 0. else Stdlib.Float.max (-8.64e15) (Stdlib.Float.min 8.64e15 t) in
  let days = Stdlib.Float.to_int (Stdlib.floor (t /. 86400000.)) in
  let ms = Stdlib.Float.to_int (Stdlib.floor (t -. (Stdlib.Float.of_int days *. 86400000.))) in
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) + (if m <= 2 then 1 else 0) in
  Stdlib.Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" y m d (ms / 3600000) (ms / 60000 mod 60) (ms / 1000 mod 60)
    (ms mod 1000)|};
    e "Nl_rt.Ui.to_stamp" [ "Nl_rt.Ui.now" ]
      {|let to_stamp (t : now) : float = t|};
    e "Nl_rt.Ui.instant" [ "Nl_rt.Ui.now"; "Nl_rt.Wide.of_float_floor"; "Nl_rt.Wide.zero" ]
      {|let instant (t : now) : Wide.t = let u = t *. 1000. in if Stdlib.Float.is_finite u && Stdlib.Float.abs u < 4611686018427387904. then Wide.of_float_floor u else Wide.zero|};
    e "Nl_rt.Ui.parse_gmt_offset" []
      {|let parse_gmt_offset (s : string) : int option =
  let n = Stdlib.String.length s in
  let digit i = let c = Stdlib.String.get s i in if c >= '0' && c <= '9' then Some (Stdlib.Char.code c - 48) else None in
  let two i = match (digit i, digit (i + 1)) with Some a, Some b -> Some ((a * 10) + b) | _ -> None in
  if n < 3 || Stdlib.String.sub s 0 3 <> "GMT" then None
  else if n = 3 then Some 0
  else
    let sign = match Stdlib.String.get s 3 with '+' -> 1 | '-' -> -1 | _ -> 0 in
    if sign = 0 || (n <> 9 && n <> 12) || Stdlib.String.get s 6 <> ':' || (n = 12 && Stdlib.String.get s 9 <> ':') then None
    else
      match (two 4, two 7, if n = 12 then two 10 else Some 0) with
      | Some h, Some m, Some sec when h <= 23 && m <= 59 && sec <= 59 -> Some (sign * ((h * 3600) + (m * 60) + sec))
      | _ -> None|};
    t "Nl_rt.Ui.meth" []
      {|type meth = Get | Head | Post | Put | Patch | Delete [@@warning "-37"]|};
    e "Nl_rt.Ui.meth_name" [ "Nl_rt.Ui.meth" ]
      {|let meth_name (m : meth) : string =
  match m with Get -> "GET" | Head -> "HEAD" | Post -> "POST" | Put -> "PUT" | Patch -> "PATCH" | Delete -> "DELETE"|};
    t "Nl_rt.Ui.request" [ "Nl_rt.Ui.meth" ]
      {|type request = { meth : meth; url : string; headers : (string * string) list; body : string option; timeout_ms : int } [@@warning "-69"]|};
    e "Nl_rt.Ui.request" [ "Nl_rt.Ui.meth" ]
      {|let request (url : string) : request = { meth = Get; url; headers = []; body = None; timeout_ms = 30000 }
[@@warning "-32"]|};
    e "Nl_rt.Ui.with_method" [ "Nl_rt.Ui.meth"; "Nl_rt.Ui.request" ]
      {|let with_method (m : meth) (r : request) : request = { r with meth = m }|};
    e "Nl_rt.Ui.with_header" [ "Nl_rt.Ui.request" ]
      {|let with_header (name : string) (v : string) (r : request) : request = { r with headers = r.headers @ [ (name, v) ] }|};
    e "Nl_rt.Ui.with_body" [ "Nl_rt.Ui.request" ]
      {|let with_body (b : string) (r : request) : request = { r with body = Some b }|};
    e "Nl_rt.Ui.with_timeout_ms" [ "Nl_rt.Ui.request" ]
      {|let with_timeout_ms (ms : int) (r : request) : request = { r with timeout_ms = ms }|};
    t "Nl_rt.Ui.response" []
      {|type response = { status : int; headers : (string * string) list; body : string } [@@warning "-69"]|};
    e "Nl_rt.Ui.status_of" [ "Nl_rt.Ui.response" ]
      {|let status_of (r : response) : int = r.status|};
    e "Nl_rt.Ui.body_of" [ "Nl_rt.Ui.response" ]
      {|let body_of (r : response) : string = r.body|};
    e "Nl_rt.Ui.headers_of" [ "Nl_rt.Ui.response" ]
      {|let headers_of (r : response) : (string * string) list = r.headers|};
    e "Nl_rt.Ui.header_opt" [ "Nl_rt.Ui.response" ]
      {|let header_opt (r : response) (name : string) : string option =
  let n = Stdlib.String.lowercase_ascii name in
  Stdlib.List.find_map (fun (k, v) -> if Stdlib.String.lowercase_ascii k = n then Some v else None) r.headers|};
    e "Nl_rt.Ui.make_response" [ "Nl_rt.Ui.response" ]
      {|let make_response (status : int) (headers : (string * string) list) (body : string) : response = { status; headers; body }|};
    t "Nl_rt.Ui.error" []
      {|type error = Offline | Network of string | Lost of string | Timeout of int | Decode of string | In_doubt of error [@@warning "-37"]|};
    t "Nl_rt.Ui.reply" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.error" ]
      {|type reply = Reply of response | Reply_refused of error | Reply_unknown of error [@@warning "-37"]|};
    e "Nl_rt.Ui.outcome_of_reply" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.reply"; "Nl_rt.Outcome.t" ]
      {|let outcome_of_reply (r : reply) : (response, error) Outcome.t =
  match r with Reply v -> Outcome.Done v | Reply_refused e -> Outcome.Refused e | Reply_unknown e -> Outcome.Unknown e|};
    e "Nl_rt.Ui.reply_of_outcome" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.reply"; "Nl_rt.Outcome.t" ]
      {|let reply_of_outcome (o : (response, error) Outcome.t) : reply =
  match o with Outcome.Done v -> Reply v | Outcome.Refused e -> Reply_refused e | Outcome.Unknown e -> Reply_unknown e|};
    t "Nl_rt.Ui.failure" []
      {|type failure = Rejected of string | Timed_out | Body_lost of string [@@warning "-37"]|};
    e "Nl_rt.Ui.classify" [ "Nl_rt.Ui.request"; "Nl_rt.Ui.response"; "Nl_rt.Ui.reply"; "Nl_rt.Ui.failure" ]
      {|let classify (req : request) ~(online : bool) (res : (response, failure) result) : reply =
  let safe = req.meth = Get || req.meth = Head in
  let fail e = if safe then Reply_refused e else Reply_unknown e in
  match res with
  | _ when not online -> Reply_refused Offline
  | Ok r -> Reply r
  | Error (Rejected m) -> fail (Network m)
  | Error Timed_out -> fail (Timeout req.timeout_ms)
  | Error (Body_lost m) -> Reply_unknown (Lost m)|};
    t "Nl_rt.Ui.slot" [ "Nl_rt.Ui.error" ]
      {|type ('k, 'r) slot = Idle | Loading of 'k * 'r option | Ready of 'k * 'r | Failed of 'k * error * 'r option [@@warning "-37"]|};
    t "Nl_rt.Ui.fetch" [ "Nl_rt.Ui.request"; "Nl_rt.Ui.reply" ]
      {|type ('k, 'a) fetch = { key : 'k; supersedes : 'k option; from_load : bool; req : request; on : reply -> 'a } [@@warning "-69"]|};
    t "Nl_rt.Ui.fx" [ "Nl_rt.Ui.fetch" ]
      {|type 'a fx =
  | Fx_none
  | Fx_batch of 'a fx list
  | Fx_delay of int * 'a
  | Fx_storage_set of string * string
  | Fx_storage_remove of string
  | Fx_replace_url of string
  | Fx_navigate of string
  | Fx_focus of string
  | Fx_log of string
  | Fx_fetch : ('k, 'a) fetch -> 'a fx
[@@warning "-37"]|};
    e "Nl_rt.Ui.none" [ "Nl_rt.Ui.fx" ]
      {|let none : 'a fx = Fx_none|};
    e "Nl_rt.Ui.batch" [ "Nl_rt.Ui.fx" ]
      {|let batch (l : 'a fx list) : 'a fx = Fx_batch l|};
    e "Nl_rt.Ui.map_fx" [ "Nl_rt.Ui.fx" ]
      {|let rec map_fx : type a b. (a -> b) -> a fx -> b fx =
 fun f fx ->
  match fx with
  | Fx_none -> Fx_none
  | Fx_batch l -> Fx_batch (Stdlib.List.map (map_fx f) l)
  | Fx_delay (ms, a) -> Fx_delay (ms, f a)
  | Fx_storage_set (k, v) -> Fx_storage_set (k, v)
  | Fx_storage_remove k -> Fx_storage_remove k
  | Fx_replace_url u -> Fx_replace_url u
  | Fx_navigate u -> Fx_navigate u
  | Fx_focus i -> Fx_focus i
  | Fx_log s -> Fx_log s
  | Fx_fetch c -> Fx_fetch { c with on = (fun r -> f (c.on r)) }|};
    e "Nl_rt.Ui.delay" [ "Nl_rt.Ui.fx" ]
      {|let delay (ms : int) (a : 'a) : 'a fx = Fx_delay (ms, a)|};
    e "Nl_rt.Ui.storage_set" [ "Nl_rt.Ui.fx" ]
      {|let storage_set (k : string) (v : string) : 'a fx = Fx_storage_set (k, v)|};
    e "Nl_rt.Ui.storage_remove" [ "Nl_rt.Ui.fx" ]
      {|let storage_remove (k : string) : 'a fx = Fx_storage_remove k|};
    e "Nl_rt.Ui.replace_url" [ "Nl_rt.Ui.fx" ]
      {|let replace_url (u : string) : 'a fx = Fx_replace_url u|};
    e "Nl_rt.Ui.navigate" [ "Nl_rt.Ui.fx" ]
      {|let navigate (u : string) : 'a fx = Fx_navigate u|};
    e "Nl_rt.Ui.focus" [ "Nl_rt.Ui.fx" ]
      {|let focus (id : string) : 'a fx = Fx_focus id|};
    e "Nl_rt.Ui.log" [ "Nl_rt.Ui.fx" ]
      {|let log (s : string) : 'a fx = Fx_log s|};
    e "Nl_rt.Ui.fetch" [ "Nl_rt.Ui.request"; "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.outcome_of_reply"; "Nl_rt.Ui.fx"; "Nl_rt.Outcome.t" ]
      {|let fetch (k : 'k) (req : request) (on : 'k -> (response, error) Outcome.t -> 'a) : 'a fx =
  Fx_fetch { key = k; supersedes = None; from_load = false; req; on = (fun r -> on k (outcome_of_reply r)) }
[@@warning "-32"]|};
    e "Nl_rt.Ui.ready_opt" [ "Nl_rt.Ui.slot" ]
      {|let ready_opt (s : ('k, 'r) slot) : 'r option =
  match s with Idle -> None | Loading (_, p) -> p | Ready (_, r) -> Some r | Failed (_, _, p) -> p|};
    e "Nl_rt.Ui.is_loading" [ "Nl_rt.Ui.slot" ]
      {|let is_loading (s : ('k, 'r) slot) : bool = match s with Loading _ -> true | Idle | Ready _ | Failed _ -> false|};
    e "Nl_rt.Ui.reset" [ "Nl_rt.Ui.slot" ]
      {|let reset (_ : ('k, 'r) slot) : ('k, 'r) slot = Idle|};
    e "Nl_rt.Ui.load" [ "Nl_rt.Ui.request"; "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.outcome_of_reply"; "Nl_rt.Ui.slot"; "Nl_rt.Ui.fx"; "Nl_rt.Ui.ready_opt"; "Nl_rt.Outcome.t" ]
      {|let load (slot : ('k, 'r) slot) (k : 'k) (req : request) (on : 'k -> (response, error) Outcome.t -> 'a) : ('k, 'r) slot * 'a fx =
  match slot with
  | Loading (k', _) when Stdlib.compare k' k = 0 -> (slot, Fx_none)
  | _ ->
      let supersedes = match slot with Loading (k', _) -> Some k' | Idle | Ready _ | Failed _ -> None in
      (Loading (k, ready_opt slot), Fx_fetch { key = k; supersedes; from_load = true; req; on = (fun r -> on k (outcome_of_reply r)) })|};
    e "Nl_rt.Ui.settle" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.slot"; "Nl_rt.Outcome.t" ]
      {|let settle (slot : ('k, 'r) slot) (k : 'k) (o : (response, error) Outcome.t) (decode : response -> ('r, string) result) : ('k, 'r) slot =
  match slot with
  | Loading (k', prev) when Stdlib.compare k' k = 0 -> (
      match o with
      | Outcome.Done resp -> ( match decode resp with Ok r -> Ready (k, r) | Error m -> Failed (k, Decode m, prev))
      | Outcome.Refused e -> Failed (k, e, prev)
      | Outcome.Unknown e -> Failed (k, In_doubt e, prev))
  | Idle | Loading _ | Ready _ | Failed _ -> slot|};
    t "Nl_rt.Ui.sub" [ "Nl_rt.Ui.now" ]
      {|type 'a sub =
  | Every of int * (now -> 'a)
  | On_hash of (string -> 'a)
  | On_key of (string -> 'a)
  | On_visibility of (bool -> 'a)
  | On_storage of string * (string option -> 'a)
  | On_online of (bool -> 'a)
[@@warning "-37"]|};
    e "Nl_rt.Ui.every" [ "Nl_rt.Ui.now"; "Nl_rt.Ui.sub" ]
      {|let every (ms : int) (f : now -> 'a) : 'a sub = Every (ms, f)|};
    e "Nl_rt.Ui.on_hash" [ "Nl_rt.Ui.sub" ]
      {|let on_hash (f : string -> 'a) : 'a sub = On_hash f|};
    e "Nl_rt.Ui.on_key" [ "Nl_rt.Ui.sub" ]
      {|let on_key (f : string -> 'a) : 'a sub = On_key f|};
    e "Nl_rt.Ui.on_visibility" [ "Nl_rt.Ui.sub" ]
      {|let on_visibility (f : bool -> 'a) : 'a sub = On_visibility f|};
    e "Nl_rt.Ui.on_storage" [ "Nl_rt.Ui.sub" ]
      {|let on_storage (k : string) (f : string option -> 'a) : 'a sub = On_storage (k, f)|};
    e "Nl_rt.Ui.on_online" [ "Nl_rt.Ui.sub" ]
      {|let on_online (f : bool -> 'a) : 'a sub = On_online f|};
    e "Nl_rt.Ui.sub_key" [ "Nl_rt.Ui.sub" ]
      {|let sub_key (s : 'a sub) : string =
  match s with
  | Every (ms, _) -> "every:" ^ Stdlib.string_of_int ms
  | On_hash _ -> "hash"
  | On_key _ -> "key"
  | On_visibility _ -> "visibility"
  | On_storage (k, _) -> "storage:" ^ k
  | On_online _ -> "online"|};
    e "Nl_rt.Ui.sub_diff" [ "Nl_rt.Ui.sub"; "Nl_rt.Ui.sub_key" ]
      {|let sub_diff (old : (string * 'a sub) list) (subs : 'a sub list) : (string * 'a sub) list * string list * (string * 'a sub) list =
  let fresh =
    Stdlib.List.rev
      (Stdlib.List.fold_left
         (fun acc s ->
           let k = sub_key s in
           if Stdlib.List.mem_assoc k acc then Stdlib.List.map (fun (k', s') -> if k' = k then (k', s) else (k', s')) acc
           else (k, s) :: acc)
         [] subs)
  in
  let started = Stdlib.List.filter (fun (k, _) -> not (Stdlib.List.mem_assoc k old)) fresh in
  let stopped = Stdlib.List.filter_map (fun (k, _) -> if Stdlib.List.mem_assoc k fresh then None else Some k) old in
  let kept = Stdlib.List.filter (fun (k, _) -> Stdlib.List.mem_assoc k old) fresh in
  (started, stopped, kept)|};
    t "Nl_rt.Ui.form" []
      {|type form = (string * string) list|};
    e "Nl_rt.Ui.field_opt" [ "Nl_rt.Ui.form" ]
      {|let field_opt (f : form) (name : string) : string option = Stdlib.List.assoc_opt name f|};
    t "Nl_rt.Ui.handler" [ "Nl_rt.Ui.form" ]
      {|type 'a handler =
  | H_click of 'a
  | H_input of (string -> 'a)
  | H_change of (string -> 'a)
  | H_submit of (form -> 'a)
  | H_key_down of (string -> 'a)
[@@warning "-37"]|};
    t "Nl_rt.Ui.prop" []
      {|type prop = P_value of string | P_checked of bool | P_disabled of bool | P_selected of bool [@@warning "-37"]|};
    t "Nl_rt.Ui.attr" [ "Nl_rt.Ui.handler"; "Nl_rt.Ui.prop" ]
      {|type 'a attr = A_attr of string * string | A_prop of prop | A_on of 'a handler [@@warning "-37"]|};
    t "Nl_rt.Ui.node" [ "Nl_rt.Ui.attr" ]
      {|type 'a node = N_el of string * 'a attr list * 'a node list | N_text of string | N_html of string | N_keyed of string * 'a node
[@@warning "-37"]|};
    e "Nl_rt.Ui.el" [ "Nl_rt.Ui.attr"; "Nl_rt.Ui.node" ]
      {|let el (tag : string) (attrs : 'a attr list) (kids : 'a node list) : 'a node = N_el (tag, attrs, kids)|};
    e "Nl_rt.Ui.text" [ "Nl_rt.Ui.node" ]
      {|let text (s : string) : 'a node = N_text s|};
    e "Nl_rt.Ui.html" [ "Nl_rt.Ui.node" ]
      {|let html (s : string) : 'a node = N_html s|};
    e "Nl_rt.Ui.keyed" [ "Nl_rt.Ui.node" ]
      {|let keyed (k : string) (n : 'a node) : 'a node = N_keyed (k, n)|};
    e "Nl_rt.Ui.attr" []
      {|let attr (name : string) (v : string) : 'a attr = A_attr (name, v)
[@@warning "-32"]|};
    e "Nl_rt.Ui.data" [ "Nl_rt.Ui.attr" ]
      {|let data (name : string) (v : string) : 'a attr = A_attr ("data-" ^ name, v)|};
    e "Nl_rt.Ui.class_" [ "Nl_rt.Ui.attr" ]
      {|let class_ (c : string) : 'a attr = A_attr ("class", c)|};
    e "Nl_rt.Ui.id" [ "Nl_rt.Ui.attr" ]
      {|let id (i : string) : 'a attr = A_attr ("id", i)|};
    e "Nl_rt.Ui.href" [ "Nl_rt.Ui.attr" ]
      {|let href (u : string) : 'a attr = A_attr ("href", u)|};
    e "Nl_rt.Ui.src" [ "Nl_rt.Ui.attr" ]
      {|let src (u : string) : 'a attr = A_attr ("src", u)|};
    e "Nl_rt.Ui.value" [ "Nl_rt.Ui.attr" ]
      {|let value (v : string) : 'a attr = A_prop (P_value v)|};
    e "Nl_rt.Ui.checked" [ "Nl_rt.Ui.attr" ]
      {|let checked (b : bool) : 'a attr = A_prop (P_checked b)|};
    e "Nl_rt.Ui.disabled" [ "Nl_rt.Ui.attr" ]
      {|let disabled (b : bool) : 'a attr = A_prop (P_disabled b)|};
    e "Nl_rt.Ui.selected" [ "Nl_rt.Ui.attr" ]
      {|let selected (b : bool) : 'a attr = A_prop (P_selected b)|};
    e "Nl_rt.Ui.select" [ "Nl_rt.Ui.attr"; "Nl_rt.Ui.node" ]
      {|let select (attrs : 'a attr list) (placeholder : string) (options : (string * string) list) (current : string option) : 'a node =
  let rec first i l = match (l, current) with (v, _) :: rest, Some c when c <> "" -> if v = c then Some i else first (i + 1) rest | _ -> None in
  let hit = first 0 options in
  let opt i (v, label) = N_el ("option", [ A_prop (P_value v); A_prop (P_selected (hit = Some i)) ], [ N_text label ]) in
  let v = match (hit, current) with Some _, Some c -> c | _ -> "" in
  N_el
    ( "select",
      attrs @ [ A_prop (P_value v) ],
      N_el ("option", [ A_prop (P_value ""); A_prop (P_selected (hit = None)); A_prop (P_disabled true) ], [ N_text placeholder ])
      :: Stdlib.List.mapi opt options )|};
    e "Nl_rt.Ui.on_click" [ "Nl_rt.Ui.attr" ]
      {|let on_click (a : 'a) : 'a attr = A_on (H_click a)|};
    e "Nl_rt.Ui.on_input" [ "Nl_rt.Ui.attr" ]
      {|let on_input (f : string -> 'a) : 'a attr = A_on (H_input f)|};
    e "Nl_rt.Ui.on_change" [ "Nl_rt.Ui.attr" ]
      {|let on_change (f : string -> 'a) : 'a attr = A_on (H_change f)|};
    e "Nl_rt.Ui.on_submit" [ "Nl_rt.Ui.form"; "Nl_rt.Ui.attr" ]
      {|let on_submit (f : form -> 'a) : 'a attr = A_on (H_submit f)|};
    e "Nl_rt.Ui.on_key_down" [ "Nl_rt.Ui.attr" ]
      {|let on_key_down (f : string -> 'a) : 'a attr = A_on (H_key_down f)|};
    e "Nl_rt.Ui.escape_html" []
      {|let escape_html (s : string) : string =
  let b = Stdlib.Buffer.create (Stdlib.String.length s) in
  Stdlib.String.iter
    (fun c ->
      match c with
      | '&' -> Stdlib.Buffer.add_string b "&amp;"
      | '<' -> Stdlib.Buffer.add_string b "&lt;"
      | '>' -> Stdlib.Buffer.add_string b "&gt;"
      | '"' -> Stdlib.Buffer.add_string b "&quot;"
      | '\'' -> Stdlib.Buffer.add_string b "&#39;"
      | c -> Stdlib.Buffer.add_char b c)
    s;
  Stdlib.Buffer.contents b|};
    e "Nl_rt.Ui.void_element" []
      {|let void_element (tag : string) : bool = Stdlib.List.mem tag [ "area"; "br"; "col"; "hr"; "img"; "input"; "source"; "track"; "wbr" ]|};
    e "Nl_rt.Ui.to_html" [ "Nl_rt.Ui.attr"; "Nl_rt.Ui.node"; "Nl_rt.Ui.escape_html"; "Nl_rt.Ui.void_element" ]
      {|let to_html (n : 'a node) : string =
  let b = Stdlib.Buffer.create 256 in
  let pair k v = Stdlib.Buffer.add_string b (" " ^ k ^ "=\"" ^ escape_html v ^ "\"") in
  let same_prop (p : prop) (q : prop) : bool =
    match (p, q) with
    | P_value _, P_value _ | P_checked _, P_checked _ | P_disabled _, P_disabled _ | P_selected _, P_selected _ -> true
    | (P_value _ | P_checked _ | P_disabled _ | P_selected _), _ -> false
  in
  let add_attrs (tag : string) (attrs : 'a attr list) =
    let kvs, ps =
      Stdlib.List.fold_left
        (fun (kvs, ps) a ->
          match a with
          | A_attr (k, v) -> ((if Stdlib.List.mem_assoc k kvs then Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) kvs else kvs @ [ (k, v) ]), ps)
          | A_prop p -> (kvs, if Stdlib.List.exists (same_prop p) ps then Stdlib.List.map (fun q -> if same_prop p q then p else q) ps else ps @ [ p ])
          | A_on _ -> (kvs, ps))
        ([], []) attrs
    in
    Stdlib.List.iter (fun (k, v) -> pair k v) kvs;
    Stdlib.List.iter
      (fun p ->
        match p with
        | P_value v -> if tag <> "select" then pair "value" v
        | P_checked true -> Stdlib.Buffer.add_string b " checked"
        | P_disabled true -> Stdlib.Buffer.add_string b " disabled"
        | P_selected true -> Stdlib.Buffer.add_string b " selected"
        | P_checked false | P_disabled false | P_selected false -> ())
      ps
  in
  let rec go (stack : (string, 'a node) Stdlib.Either.t list) =
    match stack with
    | [] -> ()
    | Stdlib.Either.Left tag :: rest ->
        Stdlib.Buffer.add_string b ("</" ^ tag ^ ">");
        go rest
    | Stdlib.Either.Right (N_text s) :: rest ->
        Stdlib.Buffer.add_string b (escape_html s);
        go rest
    | Stdlib.Either.Right (N_html s) :: rest ->
        Stdlib.Buffer.add_string b ("<span>" ^ s ^ "</span>");
        go rest
    | Stdlib.Either.Right (N_keyed (_, k)) :: rest -> go (Stdlib.Either.Right k :: rest)
    | Stdlib.Either.Right (N_el (tag, attrs, kids)) :: rest ->
        Stdlib.Buffer.add_string b ("<" ^ tag);
        add_attrs tag attrs;
        Stdlib.Buffer.add_char b '>';
        if void_element tag then go rest
        else go (Stdlib.List.rev_append (Stdlib.List.rev_map (fun k -> Stdlib.Either.Right k) kids) (Stdlib.Either.Left tag :: rest))
  in
  go [ Stdlib.Either.Right n ];
  Stdlib.Buffer.contents b|};
    t "Nl_rt.Ui.program" [ "Nl_rt.Ui.fx"; "Nl_rt.Ui.sub"; "Nl_rt.Ui.node" ]
      {|type ('w, 'a) program = {
  init : unit -> 'w * 'a fx list;
  update : 'w -> 'a -> 'w * 'a fx list;
  view : 'w -> 'a node;
  subs : 'w -> 'a sub list;
}
[@@warning "-69"]|};
    e "Nl_rt.Ui.make" [ "Nl_rt.Ui.fx"; "Nl_rt.Ui.sub"; "Nl_rt.Ui.node"; "Nl_rt.Ui.program" ]
      {|let make ~(init : unit -> 'w * 'a fx list) ~(update : 'w -> 'a -> 'w * 'a fx list) ~(view : 'w -> 'a node) ~(subs : 'w -> 'a sub list) : ('w, 'a) program =
  { init; update; view; subs }|};
    e "Nl_rt.Ui.step" [ "Nl_rt.Ui.fx"; "Nl_rt.Ui.program" ]
      {|let step (p : ('w, 'a) program) (w : 'w) (a : 'a) : 'w * 'a fx list = p.update w a|};
    t "Nl_rt.Ui_render.DOM" [ "Nl_rt.Ui.prop"; "Nl_rt.Ui.form" ]
      {|module type DOM = sig
  type node
  type event

  val create_element : string -> node
  val create_text : string -> node
  val set_text : node -> string -> unit
  val set_attribute : node -> string -> string -> unit
  val remove_attribute : node -> string -> unit
  val set_property : node -> Ui.prop -> unit
  val remove_property : node -> string -> unit
  val set_inner_html : node -> string -> unit
  val append : node -> node -> unit
  val replace : node -> old:node -> node -> unit
  val remove : node -> node -> unit
  val add_listener : node -> string -> (event -> unit) -> unit
  val add_prevent_default : node -> string -> unit
  val remove_listener : node -> string -> unit
  val child_count : node -> int
  val nth_child : node -> int -> node
  val event_value : event -> string
  val event_fields : event -> Ui.form
  val prevent_default : event -> unit
end|};
    e "Nl_rt.Ui_render.Make" [ "Nl_rt.Ui_render.DOM"; "Nl_rt.Ui.prop"; "Nl_rt.Ui.handler"; "Nl_rt.Ui.attr"; "Nl_rt.Ui.node" ]
      {|module Make (D : DOM) : sig type 'a t val mount : D.node -> ('a -> unit) -> 'a t val render : 'a t -> 'a Ui.node -> unit end = struct
  type 'a r = { vn : 'a Ui.node; key : string option; dom : D.node; kids : 'a r list; evs : string list }

  type 'a t = { root : D.node; dispatch : 'a -> unit; mutable top : 'a r list }

  let mount (root : D.node) (dispatch : 'a -> unit) : 'a t = { root; dispatch; top = [] }

  let rec unkey (key : string option) (n : 'a Ui.node) : string option * 'a Ui.node =
    match n with
    | Ui.N_keyed (k, inner) -> unkey (match key with None -> Some k | Some _ -> key) inner
    | Ui.N_el _ | Ui.N_text _ | Ui.N_html _ -> (key, n)

  let prop_name (p : Ui.prop) : string =
    match p with Ui.P_value _ -> "value" | Ui.P_checked _ -> "checked" | Ui.P_disabled _ -> "disabled" | Ui.P_selected _ -> "selected"

  let event_name (h : 'a Ui.handler) : string =
    match h with
    | Ui.H_click _ -> "click"
    | Ui.H_input _ -> "input"
    | Ui.H_change _ -> "change"
    | Ui.H_submit _ -> "submit"
    | Ui.H_key_down _ -> "keydown"

  let fire (dispatch : 'a -> unit) (h : 'a Ui.handler) (e : D.event) : unit =
    match h with
    | Ui.H_click a -> dispatch a
    | Ui.H_input f | Ui.H_change f | Ui.H_key_down f -> dispatch (f (D.event_value e))
    | Ui.H_submit f ->
        D.prevent_default e;
        dispatch (f (D.event_fields e))

  let attrs_of (attrs : 'a Ui.attr list) : (string * string) list =
    Stdlib.List.fold_left
      (fun acc a ->
        match a with
        | Ui.A_attr (k, v) -> if Stdlib.List.mem_assoc k acc then Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) acc else acc @ [ (k, v) ]
        | Ui.A_prop _ | Ui.A_on _ -> acc)
      [] attrs

  let props_of (attrs : 'a Ui.attr list) : Ui.prop list =
    Stdlib.List.filter_map (fun a -> match a with Ui.A_prop p -> Some p | Ui.A_attr _ | Ui.A_on _ -> None) attrs

  let bind (dispatch : 'a -> unit) (dom : D.node) (tag : string) (attrs : 'a Ui.attr list) : string list =
    let hs = Stdlib.List.filter_map (fun a -> match a with Ui.A_on h -> Some h | Ui.A_attr _ | Ui.A_prop _ -> None) attrs in
    let names = Stdlib.List.fold_left (fun acc h -> let n = event_name h in if Stdlib.List.mem n acc then acc else acc @ [ n ]) [] hs in
    let names = if tag = "form" && not (Stdlib.List.mem "submit" names) then names @ [ "submit" ] else names in
    Stdlib.List.iter
      (fun n ->
        match Stdlib.List.filter (fun h -> event_name h = n) hs with
        | [] -> D.add_prevent_default dom n
        | mine -> D.add_listener dom n (fun e -> Stdlib.List.iter (fun h -> fire dispatch h e) mine))
      names;
    names

  let rec create (dispatch : 'a -> unit) (n : 'a Ui.node) : 'a r =
    let key, vn = unkey None n in
    match vn with
    | Ui.N_text s -> { vn; key; dom = D.create_text s; kids = []; evs = [] }
    | Ui.N_html s ->
        let dom = D.create_element "span" in
        D.set_inner_html dom s;
        { vn; key; dom; kids = []; evs = [] }
    | Ui.N_el (tag, attrs, children) ->
        let dom = D.create_element tag in
        Stdlib.List.iter (fun (k, v) -> D.set_attribute dom k v) (attrs_of attrs);
        let evs = bind dispatch dom tag attrs in
        let kids = Stdlib.List.rev (Stdlib.List.rev_map (create dispatch) children) in
        Stdlib.List.iter (fun k -> D.append dom k.dom) kids;
        Stdlib.List.iter (fun p -> D.set_property dom p) (props_of attrs);
        { vn; key; dom; kids; evs }
    | Ui.N_keyed (_, inner) -> { (create dispatch inner) with key }

  let rec patch (dispatch : 'a -> unit) (parent : D.node) (old : 'a r) (n : 'a Ui.node) : 'a r =
    let key, vn = unkey None n in
    let fresh () =
      let r = create dispatch n in
      D.replace parent ~old:old.dom r.dom;
      r
    in
    match (old.vn, vn) with
    | Ui.N_text a, Ui.N_text b ->
        if a <> b then D.set_text old.dom b;
        { old with vn; key }
    | Ui.N_html a, Ui.N_html b ->
        if a <> b then D.set_inner_html old.dom b;
        { old with vn; key }
    | Ui.N_el (t0, a0, _), Ui.N_el (t1, a1, children) when t0 = t1 ->
        let dom = old.dom in
        let olda = attrs_of a0 and newa = attrs_of a1 in
        Stdlib.List.iter (fun (k, _) -> if not (Stdlib.List.mem_assoc k newa) then D.remove_attribute dom k) olda;
        Stdlib.List.iter (fun (k, v) -> if Stdlib.List.assoc_opt k olda <> Some v then D.set_attribute dom k v) newa;
        Stdlib.List.iter (fun e -> D.remove_listener dom e) old.evs;
        let evs = bind dispatch dom t1 a1 in
        let kids = reconcile dispatch dom old.kids children in
        let newp = props_of a1 in
        Stdlib.List.iter
          (fun p -> let nm = prop_name p in if not (Stdlib.List.exists (fun q -> prop_name q = nm) newp) then D.remove_property dom nm)
          (props_of a0);
        Stdlib.List.iter (fun p -> D.set_property dom p) newp;
        { vn; key; dom; kids; evs }
    | (Ui.N_text _ | Ui.N_html _ | Ui.N_el _ | Ui.N_keyed _), _ -> fresh ()

  and reconcile (dispatch : 'a -> unit) (parent : D.node) (olds : 'a r list) (news : 'a Ui.node list) : 'a r list =
    let olds = Stdlib.Array.of_list olds in
    let used = Stdlib.Array.make (Stdlib.Array.length olds) false in
    let news = Stdlib.Array.of_list news in
    let matched = Stdlib.Array.make (Stdlib.Array.length news) (-1) in
    Stdlib.Array.iteri
      (fun i n ->
        match unkey None n with
        | Some k, _ ->
            let rec find j =
              if j >= Stdlib.Array.length olds then ()
              else if (not used.(j)) && olds.(j).key = Some k then (
                used.(j) <- true;
                matched.(i) <- j)
              else find (j + 1)
            in
            find 0
        | None, _ -> ())
      news;
    Stdlib.Array.iteri
      (fun i n ->
        match unkey None n with
        | None, _ when i < Stdlib.Array.length olds && (not used.(i)) && olds.(i).key = None ->
            used.(i) <- true;
            matched.(i) <- i
        | _ -> ())
      news;
    Stdlib.Array.iteri (fun j o -> if not used.(j) then D.remove parent o.dom) olds;
    let placed =
      Stdlib.Array.mapi
        (fun i n -> if matched.(i) >= 0 then (patch dispatch parent olds.(matched.(i)) n, true) else (create dispatch n, false))
        news
    in
    let rec first_off i =
      if i >= Stdlib.Array.length placed then i
      else
        let r, attached = placed.(i) in
        if attached && i < D.child_count parent && D.nth_child parent i == r.dom then first_off (i + 1) else i
    in
    let start = first_off 0 in
    Stdlib.Array.iteri
      (fun i (r, attached) ->
        if i >= start then (
          if attached then D.remove parent r.dom;
          D.append parent r.dom))
      placed;
    Stdlib.Array.to_list (Stdlib.Array.map fst placed)

  let render (st : 'a t) (n : 'a Ui.node) : unit = st.top <- reconcile st.dispatch st.root st.top [ n ]
end|};
    t "Nl_rt.Ui_fake_dom.event" [ "Nl_rt.Ui.form" ]
      {|type event = { value : string; fields : Ui.form; mutable prevented : bool } [@@warning "-69"]|};
    t "Nl_rt.Ui_fake_dom.node" [ "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui.prop" ]
      {|type node = {
  nid : int;
  tag : string;
  mutable text : string;
  mutable attrs : (string * string) list;
  mutable props : Ui.prop list;
  mutable inner : string option;
  mutable kids : node list;
  mutable listeners : (string * (event -> unit)) list;
  mutable prevents : string list;
  mutable parent : node option;
}
[@@warning "-69"]|};
    e "Nl_rt.Ui_fake_dom.next_id" []
      {|let next_id = ref 0|};
    e "Nl_rt.Ui_fake_dom.fresh" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.next_id" ]
      {|let fresh (tag : string) (text : string) : node =
  Stdlib.incr next_id;
  { nid = !next_id; tag; text; attrs = []; props = []; inner = None; kids = []; listeners = []; prevents = []; parent = None }|};
    e "Nl_rt.Ui_fake_dom.create_element" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.fresh" ]
      {|let create_element (tag : string) : node = fresh tag ""|};
    e "Nl_rt.Ui_fake_dom.create_text" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.fresh" ]
      {|let create_text (s : string) : node = fresh "#text" s|};
    e "Nl_rt.Ui_fake_dom.set_text" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let set_text (n : node) (s : string) : unit = n.text <- s|};
    e "Nl_rt.Ui_fake_dom.set_attribute" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let set_attribute (n : node) (k : string) (v : string) : unit =
  if Stdlib.List.mem_assoc k n.attrs then n.attrs <- Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) n.attrs
  else n.attrs <- n.attrs @ [ (k, v) ]|};
    e "Nl_rt.Ui_fake_dom.remove_attribute" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let remove_attribute (n : node) (k : string) : unit = n.attrs <- Stdlib.List.filter (fun (k', _) -> k' <> k) n.attrs|};
    e "Nl_rt.Ui_fake_dom.same_prop" [ "Nl_rt.Ui.prop" ]
      {|let same_prop (a : Ui.prop) (b : Ui.prop) : bool =
  match (a, b) with
  | Ui.P_value _, Ui.P_value _ | Ui.P_checked _, Ui.P_checked _ | Ui.P_disabled _, Ui.P_disabled _ | Ui.P_selected _, Ui.P_selected _ -> true
  | (Ui.P_value _ | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _), _ -> false|};
    e "Nl_rt.Ui_fake_dom.put_prop" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.same_prop" ]
      {|let put_prop (n : node) (p : Ui.prop) : unit =
  if Stdlib.List.exists (same_prop p) n.props then n.props <- Stdlib.List.map (fun q -> if same_prop p q then p else q) n.props
  else n.props <- n.props @ [ p ]|};
    e "Nl_rt.Ui_fake_dom.is_disabled" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop" ]
      {|let is_disabled (n : node) : bool = Stdlib.List.mem (Ui.P_disabled true) n.props || Stdlib.List.mem_assoc "disabled" n.attrs|};
    e "Nl_rt.Ui_fake_dom.is_selected" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop" ]
      {|let is_selected (n : node) : bool = Stdlib.List.mem (Ui.P_selected true) n.props|};
    e "Nl_rt.Ui_fake_dom.text_of" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let rec text_of (n : node) : string = if n.tag = "#text" then n.text else Stdlib.String.concat "" (Stdlib.List.map text_of n.kids)|};
    e "Nl_rt.Ui_fake_dom.option_value" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.text_of" ]
      {|let option_value (n : node) : string =
  match Stdlib.List.find_map (fun p -> match p with Ui.P_value v -> Some v | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _ -> None) n.props with
  | Some v -> v
  | None -> ( match Stdlib.List.assoc_opt "value" n.attrs with Some v -> v | None -> text_of n)|};
    e "Nl_rt.Ui_fake_dom.select_at" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let select_at (n : node) : node option =
  if n.tag = "select" then Some n
  else if n.tag = "optgroup" then match n.parent with Some s when s.tag = "select" -> Some s | Some _ | None -> None
  else None|};
    e "Nl_rt.Ui_fake_dom.options" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let options (s : node) : node list =
  Stdlib.List.concat_map
    (fun k -> if k.tag = "option" then [ k ] else if k.tag = "optgroup" then Stdlib.List.filter (fun o -> o.tag = "option") k.kids else [])
    s.kids|};
    e "Nl_rt.Ui_fake_dom.pick" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.put_prop"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.options" ]
      {|let pick (s : node) (o : node) : unit = Stdlib.List.iter (fun k -> if k != o && is_selected k then put_prop k (Ui.P_selected false)) (options s)|};
    e "Nl_rt.Ui_fake_dom.reset" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.put_prop"; "Nl_rt.Ui_fake_dom.is_disabled"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.options"; "Nl_rt.Ui_fake_dom.pick" ]
      {|let reset (s : node) : unit =
  let os = options s in
  match Stdlib.List.rev (Stdlib.List.filter is_selected os) with
  | [] -> ( match Stdlib.List.find_opt (fun o -> not (is_disabled o)) os with Some o -> put_prop o (Ui.P_selected true) | None -> ())
  | last :: _ -> pick s last|};
    e "Nl_rt.Ui_fake_dom.set_property" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.put_prop"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.option_value"; "Nl_rt.Ui_fake_dom.select_at"; "Nl_rt.Ui_fake_dom.options"; "Nl_rt.Ui_fake_dom.pick"; "Nl_rt.Ui_fake_dom.reset" ]
      {|let set_property (n : node) (p : Ui.prop) : unit =
  match (p, Stdlib.Option.bind n.parent select_at) with
  | Ui.P_value v, _ when n.tag = "select" ->
      ignore
        (Stdlib.List.fold_left
           (fun found o ->
             let hit = (not found) && option_value o = v in
             if hit then put_prop o (Ui.P_selected true) else if is_selected o then put_prop o (Ui.P_selected false);
             found || hit)
           false (options n))
  | Ui.P_selected b, Some s when n.tag = "option" ->
      put_prop n p;
      if b then pick s n else reset s
  | (Ui.P_value _ | Ui.P_checked _ | Ui.P_disabled _ | Ui.P_selected _), _ -> put_prop n p|};
    e "Nl_rt.Ui_fake_dom.remove_property" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_fake_dom.set_property" ]
      {|let remove_property (n : node) (name : string) : unit =
  if n.tag = "select" && name = "value" then set_property n (Ui.P_value "")
  else if n.tag = "option" && name = "selected" then set_property n (Ui.P_selected false)
  else
    n.props <-
      Stdlib.List.filter
        (fun p ->
          match p with
          | Ui.P_value _ -> name <> "value"
          | Ui.P_checked _ -> name <> "checked"
          | Ui.P_disabled _ -> name <> "disabled"
          | Ui.P_selected _ -> name <> "selected")
        n.props|};
    e "Nl_rt.Ui_fake_dom.set_inner_html" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let set_inner_html (n : node) (s : string) : unit =
  n.inner <- Some s;
  n.kids <- []|};
    e "Nl_rt.Ui_fake_dom.inserted" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.select_at"; "Nl_rt.Ui_fake_dom.pick"; "Nl_rt.Ui_fake_dom.reset"; "Nl_rt.Ui_fake_dom.options" ]
      {|let inserted (parent : node) (child : node) : unit =
  child.parent <- Some parent;
  match select_at parent with
  | Some s ->
      let brought = if child.tag = "option" then [ child ] else if child.tag = "optgroup" then options child else [] in
      (match Stdlib.List.rev (Stdlib.List.filter is_selected brought) with last :: _ -> pick s last | [] -> ());
      reset s
  | None -> ()|};
    e "Nl_rt.Ui_fake_dom.removed" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.select_at"; "Nl_rt.Ui_fake_dom.reset" ]
      {|let removed (parent : node) (child : node) : unit =
  (match child.parent with Some p when p == parent -> child.parent <- None | Some _ | None -> ());
  match select_at parent with Some s -> reset s | None -> ()|};
    e "Nl_rt.Ui_fake_dom.append" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.inserted" ]
      {|let append (parent : node) (child : node) : unit =
  parent.kids <- Stdlib.List.filter (fun k -> k != child) parent.kids @ [ child ];
  inserted parent child|};
    e "Nl_rt.Ui_fake_dom.replace" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.inserted" ]
      {|let replace (parent : node) ~(old : node) (n : node) : unit =
  parent.kids <- Stdlib.List.map (fun k -> if k == old then n else k) parent.kids;
  (match old.parent with Some p when p == parent -> old.parent <- None | Some _ | None -> ());
  inserted parent n|};
    e "Nl_rt.Ui_fake_dom.remove" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.removed" ]
      {|let remove (parent : node) (child : node) : unit =
  parent.kids <- Stdlib.List.filter (fun k -> k != child) parent.kids;
  removed parent child|};
    e "Nl_rt.Ui_fake_dom.add_listener" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.event" ]
      {|let add_listener (n : node) (name : string) (f : event -> unit) : unit =
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents;
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners @ [ (name, f) ]|};
    e "Nl_rt.Ui_fake_dom.add_prevent_default" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let add_prevent_default (n : node) (name : string) : unit =
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners;
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents @ [ name ]|};
    e "Nl_rt.Ui_fake_dom.remove_listener" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let remove_listener (n : node) (name : string) : unit =
  n.listeners <- Stdlib.List.filter (fun (k, _) -> k <> name) n.listeners;
  n.prevents <- Stdlib.List.filter (fun k -> k <> name) n.prevents|};
    e "Nl_rt.Ui_fake_dom.child_count" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let child_count (n : node) : int = Stdlib.List.length n.kids|};
    e "Nl_rt.Ui_fake_dom.nth_child" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let nth_child (n : node) (i : int) : node = Stdlib.List.nth n.kids i|};
    e "Nl_rt.Ui_fake_dom.event_value" [ "Nl_rt.Ui_fake_dom.event" ]
      {|let event_value (e : event) : string = e.value|};
    e "Nl_rt.Ui_fake_dom.event_fields" [ "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui.form" ]
      {|let event_fields (e : event) : Ui.form = e.fields|};
    e "Nl_rt.Ui_fake_dom.prevent_default" [ "Nl_rt.Ui_fake_dom.event" ]
      {|let prevent_default (e : event) : unit = e.prevented <- true|};
    e "Nl_rt.Ui_fake_dom.to_html" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.prop"; "Nl_rt.Ui.escape_html"; "Nl_rt.Ui.void_element" ]
      {|let to_html (n : node) : string =
  let b = Stdlib.Buffer.create 256 in
  let pair k v = Stdlib.Buffer.add_string b (" " ^ k ^ "=\"" ^ Ui.escape_html v ^ "\"") in
  let add_prop (p : Ui.prop) =
    match p with
    | Ui.P_value v -> pair "value" v
    | Ui.P_checked true -> Stdlib.Buffer.add_string b " checked"
    | Ui.P_disabled true -> Stdlib.Buffer.add_string b " disabled"
    | Ui.P_selected true -> Stdlib.Buffer.add_string b " selected"
    | Ui.P_checked false | Ui.P_disabled false | Ui.P_selected false -> ()
  in
  let rec go (k : node) =
    if k.tag = "#text" then Stdlib.Buffer.add_string b (Ui.escape_html k.text)
    else (
      Stdlib.Buffer.add_string b ("<" ^ k.tag);
      Stdlib.List.iter (fun (a, v) -> pair a v) k.attrs;
      Stdlib.List.iter add_prop k.props;
      Stdlib.Buffer.add_char b '>';
      match k.inner with
      | Some s -> Stdlib.Buffer.add_string b (s ^ "</" ^ k.tag ^ ">")
      | None ->
          if not (Ui.void_element k.tag) then (
            Stdlib.List.iter go k.kids;
            Stdlib.Buffer.add_string b ("</" ^ k.tag ^ ">")))
  in
  Stdlib.List.iter go n.kids;
  Stdlib.Buffer.contents b|};
    e "Nl_rt.Ui_fake_dom.find_by_id" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let rec find_by_id (n : node) (id : string) : node option =
  if Stdlib.List.assoc_opt "id" n.attrs = Some id then Some n
  else Stdlib.List.fold_left (fun acc k -> match acc with Some _ -> acc | None -> find_by_id k id) None n.kids|};
    e "Nl_rt.Ui_fake_dom.fire" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.event" ]
      {|let fire (n : node) (name : string) (e : event) : bool =
  match Stdlib.List.assoc_opt name n.listeners with
  | Some f ->
      f e;
      true
  | None ->
      if Stdlib.List.mem name n.prevents then e.prevented <- true;
      false|};
    e "Nl_rt.Ui_fake_dom.node_id" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let node_id (n : node) : int = n.nid|};
    e "Nl_rt.Ui_fake_dom.ancestor_ids" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let rec ancestor_ids (n : node) : int list = match n.parent with Some p -> p.nid :: ancestor_ids p | None -> []|};
    e "Nl_rt.Ui_fake_dom.find_click_ancestor" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let rec find_click_ancestor (among : int list) (n : node) : node option =
  match n.parent with
  | Some p when Stdlib.List.mem_assoc "click" p.listeners && Stdlib.List.mem p.nid among -> Some p
  | Some p -> find_click_ancestor among p
  | None -> None|};
    e "Nl_rt.Ui_fake_dom.label" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let label (n : node) : string = match Stdlib.List.assoc_opt "id" n.attrs with Some id -> n.tag ^ "#" ^ id | None -> n.tag|};
    e "Nl_rt.Ui_fake_dom.count" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let rec count (n : node) : int = Stdlib.List.fold_left (fun acc k -> acc + 1 + count k) 0 n.kids|};
    e "Nl_rt.Ui_fake_dom.omitted_fields" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.is_disabled"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.options" ]
      {|let rec omitted_fields (n : node) : string list =
  let own =
    match Stdlib.List.assoc_opt "name" n.attrs with
    | Some name when n.tag = "select" && not (Stdlib.List.exists (fun o -> is_selected o && not (is_disabled o)) (options n)) -> [ name ]
    | Some _ | None -> []
  in
  own @ Stdlib.List.concat_map omitted_fields n.kids|};
    e "Nl_rt.Ui_fake_dom.is_select" [ "Nl_rt.Ui_fake_dom.node" ]
      {|let is_select (n : node) : bool = n.tag = "select"|};
    e "Nl_rt.Ui_fake_dom.has_option" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.is_disabled"; "Nl_rt.Ui_fake_dom.option_value"; "Nl_rt.Ui_fake_dom.options" ]
      {|let has_option (n : node) (v : string) : bool = n.tag = "select" && Stdlib.List.exists (fun o -> option_value o = v && not (is_disabled o)) (options n)|};
    t "Nl_rt.Ui_runtime.ENV" [ "Nl_rt.Ui_render.DOM"; "Nl_rt.Ui.request"; "Nl_rt.Ui.reply" ]
      {|module type ENV = sig
  type t

  module Dom : Ui_render.DOM

  val root : t -> Dom.node
  val now : t -> float
  val online : t -> bool
  val issue : t -> Ui.request -> (Ui.reply -> unit) -> int
  val abort : t -> int -> unit
  val set_timer : t -> int -> (unit -> unit) -> int
  val set_interval : t -> int -> (unit -> unit) -> int
  val clear : t -> int -> unit
  val listen : t -> string -> (string option -> unit) -> int
  val unlisten : t -> int -> unit
  val storage_set : t -> string -> string -> unit
  val storage_remove : t -> string -> unit
  val replace_url : t -> string -> unit
  val navigate : t -> string -> unit
  val focus : t -> string -> unit
  val console : t -> string -> unit
  val trace : t -> string -> unit
end|};
    e "Nl_rt.Ui_runtime.Make" [ "Nl_rt.Ui_runtime.ENV"; "Nl_rt.Ui_render.Make"; "Nl_rt.Ui.meth"; "Nl_rt.Ui.meth_name"; "Nl_rt.Ui.request"; "Nl_rt.Ui.error"; "Nl_rt.Ui.reply"; "Nl_rt.Ui.fx"; "Nl_rt.Ui.sub"; "Nl_rt.Ui.sub_diff"; "Nl_rt.Ui.node"; "Nl_rt.Ui.program" ]
      {|module Make (E : ENV) : sig type ('w, 'a) t val start : E.t -> ('w, 'a) Ui.program -> ('w, 'a) t val dispatch : ('w, 'a) t -> 'a -> unit val world : ('w, 'a) t -> 'w val env : ('w, 'a) t -> E.t end = struct
  module Rd = Ui_render.Make (E.Dom)

  type 'a pending = Pending : { id : int; key : 'k; from_load : bool; meth : Ui.meth; path : string; on : Ui.reply -> 'a } -> 'a pending

  type ('w, 'a) t = {
    env : E.t;
    prog : ('w, 'a) Ui.program;
    world : 'w ref;
    queue : 'a Stdlib.Queue.t;
    mutable draining : bool;
    mutable subs : (string * ('a Ui.sub list * int list)) list;
    mutable inflight : 'a pending list;
    mutable rd : 'a Rd.t option;
  }

  let world (t : ('w, 'a) t) : 'w = !(t.world)

  let env (t : ('w, 'a) t) : E.t = t.env

  let path_of (url : string) : string = match Stdlib.String.index_opt url '?' with Some i -> Stdlib.String.sub url 0 i | None -> url

  let same_key (a : Stdlib.Obj.t) (b : Stdlib.Obj.t) : bool = try Stdlib.compare a b = 0 with Stdlib.Invalid_argument _ -> false

  let rec flatten (fx : 'a Ui.fx) (acc : 'a Ui.fx list) : 'a Ui.fx list =
    match fx with Ui.Fx_none -> acc | Ui.Fx_batch l -> Stdlib.List.fold_right flatten l acc | _ -> fx :: acc

  let render (t : ('w, 'a) t) (n : 'a Ui.node) : unit = match t.rd with Some r -> Rd.render r n | None -> ()

  let rec dispatch (t : ('w, 'a) t) (a : 'a) : unit =
    Stdlib.Queue.push a t.queue;
    drain t

  and drain (t : ('w, 'a) t) : unit =
    if not t.draining then (
      t.draining <- true;
      Stdlib.Fun.protect
        ~finally:(fun () -> t.draining <- false)
        (fun () ->
          while not (Stdlib.Queue.is_empty t.queue) do
            step t (Stdlib.Queue.pop t.queue)
          done))

  and step (t : ('w, 'a) t) (a : 'a) : unit =
    let w, fxs = t.prog.Ui.update !(t.world) a in
    let n = t.prog.Ui.view w in
    let subs = t.prog.Ui.subs w in
    t.world := w;
    render t n;
    apply_subs t subs;
    perform_all t fxs

  and deliver (t : ('w, 'a) t) (key : string) (pick : 'a Ui.sub -> 'a option) : unit =
    match Stdlib.List.assoc_opt key t.subs with
    | Some (ss, _) ->
        Stdlib.List.iter (fun s -> match pick s with Some a -> Stdlib.Queue.push a t.queue | None -> ()) ss;
        drain t
    | None -> ()

  and start_sub (t : ('w, 'a) t) (key : string) (s : 'a Ui.sub) : int list =
    let bool_of p = p = Some "true" in
    match s with
    | Ui.Every (ms, _) ->
        [ E.set_interval t.env (Stdlib.max 1 ms) (fun () ->
              deliver t key (fun s -> match s with Ui.Every (_, f) -> Some (f (E.now t.env)) | _ -> None)) ]
    | Ui.On_hash _ ->
        [ E.listen t.env "hash" (fun p ->
              deliver t key (fun s -> match (s, p) with Ui.On_hash f, Some v -> Some (f v) | _ -> None)) ]
    | Ui.On_key _ ->
        [ E.listen t.env "key" (fun p ->
              deliver t key (fun s -> match (s, p) with Ui.On_key f, Some v -> Some (f v) | _ -> None)) ]
    | Ui.On_visibility _ ->
        [ E.listen t.env "visibility" (fun p ->
              deliver t key (fun s -> match s with Ui.On_visibility f -> Some (f (bool_of p)) | _ -> None)) ]
    | Ui.On_online _ ->
        [ E.listen t.env "online" (fun p ->
              deliver t key (fun s -> match s with Ui.On_online f -> Some (f (bool_of p)) | _ -> None)) ]
    | Ui.On_storage (k, _) ->
        [ E.listen t.env ("storage:" ^ k) (fun p ->
              deliver t key (fun s -> match s with Ui.On_storage (_, f) -> Some (f p) | _ -> None)) ]

  and apply_subs (t : ('w, 'a) t) (subs : 'a Ui.sub list) : unit =
    let old = Stdlib.List.filter_map (fun (k, (ss, _)) -> match ss with s :: _ -> Some (k, s) | [] -> None) t.subs in
    let started, stopped, _ = Ui.sub_diff old subs in
    let all k = Stdlib.List.filter (fun s -> Ui.sub_key s = k) subs in
    Stdlib.List.iter
      (fun k ->
        (match Stdlib.List.assoc_opt k t.subs with
        | Some (Ui.Every _ :: _, ids) -> Stdlib.List.iter (E.clear t.env) ids
        | Some (_, ids) -> Stdlib.List.iter (E.unlisten t.env) ids
        | None -> ());
        E.trace t.env ("sub- " ^ k))
      stopped;
    t.subs <- Stdlib.List.filter_map (fun (k, (_, ids)) -> if Stdlib.List.mem k stopped then None else Some (k, (all k, ids))) t.subs;
    Stdlib.List.iter
      (fun (k, s) ->
        t.subs <- t.subs @ [ (k, (all k, [])) ];
        let ids = start_sub t k s in
        t.subs <- Stdlib.List.map (fun (k', (s', ids')) -> if k' = k then (k', (s', ids)) else (k', (s', ids'))) t.subs;
        E.trace t.env ("sub+ " ^ k))
      started

  and perform_all (t : ('w, 'a) t) (fxs : 'a Ui.fx list) : unit =
    Stdlib.List.iter (perform t) (Stdlib.List.fold_right flatten fxs [])

  and perform (t : ('w, 'a) t) (fx : 'a Ui.fx) : unit =
    match fx with
    | Ui.Fx_none | Ui.Fx_batch _ -> ()
    | Ui.Fx_delay (ms, a) ->
        let ms = Stdlib.max 0 ms in
        E.trace t.env ("delay " ^ Stdlib.string_of_int ms);
        Stdlib.ignore (E.set_timer t.env ms (fun () -> dispatch t a))
    | Ui.Fx_storage_set (k, v) ->
        E.storage_set t.env k v;
        E.trace t.env ("storage-set " ^ k)
    | Ui.Fx_storage_remove k ->
        E.storage_remove t.env k;
        E.trace t.env ("storage-remove " ^ k)
    | Ui.Fx_replace_url u ->
        E.replace_url t.env u;
        E.trace t.env ("replace-url " ^ u)
    | Ui.Fx_navigate u ->
        E.navigate t.env u;
        E.trace t.env ("navigate " ^ u)
    | Ui.Fx_focus i ->
        E.focus t.env i;
        E.trace t.env ("focus " ^ i)
    | Ui.Fx_log m -> E.console t.env m
    | Ui.Fx_fetch f ->
        let meth = f.Ui.req.Ui.meth and path = path_of f.Ui.req.Ui.url in
        (match f.Ui.supersedes with
        | Some k_old when f.Ui.from_load ->
            let old = Stdlib.Obj.repr k_old in
            let hit, keep =
              Stdlib.List.partition
                (fun e -> match e with Pending p -> p.from_load && p.meth = meth && p.path = path && same_key (Stdlib.Obj.repr p.key) old)
                t.inflight
            in
            t.inflight <- keep;
            Stdlib.List.iter
              (fun e ->
                match e with
                | Pending p ->
                    E.abort t.env p.id;
                    E.trace t.env ("abort #" ^ Stdlib.string_of_int p.id ^ " (superseded)");
                    dispatch t (p.on (Ui.Reply_unknown (Ui.Lost "superseded"))))
              hit
        | _ -> ());
        if not (E.online t.env) then (
          E.trace t.env ("fetch offline " ^ Ui.meth_name meth ^ " " ^ f.Ui.req.Ui.url);
          dispatch t (f.Ui.on (Ui.Reply_refused Ui.Offline)))
        else
          let idr = ref None and early = ref None in
          let on = f.Ui.on in
          let id =
            E.issue t.env f.Ui.req (fun r ->
                match !idr with
                | None -> early := Some r
                | Some id ->
                    let mine e = match e with Pending p -> p.id = id in
                    if Stdlib.List.exists mine t.inflight then (
                      t.inflight <- Stdlib.List.filter (fun e -> not (mine e)) t.inflight;
                      dispatch t (on r)))
          in
          idr := Some id;
          E.trace t.env ("fetch #" ^ Stdlib.string_of_int id ^ " " ^ Ui.meth_name meth ^ " " ^ f.Ui.req.Ui.url);
          match !early with
          | Some r -> dispatch t (on r)
          | None -> t.inflight <- t.inflight @ [ Pending { id; key = f.Ui.key; from_load = f.Ui.from_load; meth; path; on } ]

  let start (env : E.t) (prog : ('w, 'a) Ui.program) : ('w, 'a) t =
    let w, fxs = prog.Ui.init () in
    let t = { env; prog; world = ref w; queue = Stdlib.Queue.create (); draining = true; subs = []; inflight = []; rd = None } in
    t.rd <- Some (Rd.mount (E.root env) (fun a -> dispatch t a));
    Stdlib.Fun.protect
      ~finally:(fun () -> t.draining <- false)
      (fun () ->
        render t (prog.Ui.view w);
        apply_subs t (prog.Ui.subs w);
        perform_all t fxs);
    drain t;
    t
end|};
    e "Nl_rt.Ui_test_env.Dom" [ "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.create_element"; "Nl_rt.Ui_fake_dom.create_text"; "Nl_rt.Ui_fake_dom.set_text"; "Nl_rt.Ui_fake_dom.set_attribute"; "Nl_rt.Ui_fake_dom.remove_attribute"; "Nl_rt.Ui_fake_dom.set_property"; "Nl_rt.Ui_fake_dom.remove_property"; "Nl_rt.Ui_fake_dom.set_inner_html"; "Nl_rt.Ui_fake_dom.append"; "Nl_rt.Ui_fake_dom.replace"; "Nl_rt.Ui_fake_dom.remove"; "Nl_rt.Ui_fake_dom.add_listener"; "Nl_rt.Ui_fake_dom.add_prevent_default"; "Nl_rt.Ui_fake_dom.remove_listener"; "Nl_rt.Ui_fake_dom.child_count"; "Nl_rt.Ui_fake_dom.nth_child"; "Nl_rt.Ui_fake_dom.event_value"; "Nl_rt.Ui_fake_dom.event_fields"; "Nl_rt.Ui_fake_dom.prevent_default" ]
      {|module Dom = Ui_fake_dom|};
    t "Nl_rt.Ui_test_env.t" [ "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui.request"; "Nl_rt.Ui.reply" ]
      {|type t = {
  mutable clock : float;
  mutable is_online : bool;
  dom_root : Ui_fake_dom.node;
  mutable fetches : (int * Ui.request * (Ui.reply -> unit) * [ `Pending | `Aborted | `Done ]) list;
  mutable timers : (float * int * int * (unit -> unit) * int option) list;
  mutable listeners : (int * string * (string option -> unit)) list;
  mutable storage : (string * string) list;
  mutable url : string;
  mutable focused : string option;
  mutable lines : string list;
  mutable next_fetch : int;
  mutable next_id : int;
  mutable seq : int;
}
[@@warning "-69"]|};
    e "Nl_rt.Ui_test_env.create" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_fake_dom.create_element" ]
      {|let create () : t =
  {
    clock = 1794182400000.;
    is_online = true;
    dom_root = Ui_fake_dom.create_element "div";
    fetches = [];
    timers = [];
    listeners = [];
    storage = [];
    url = "/";
    focused = None;
    lines = [];
    next_fetch = 0;
    next_id = 0;
    seq = 0;
  }|};
    e "Nl_rt.Ui_test_env.root" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_fake_dom.node" ]
      {|let root (e : t) : Ui_fake_dom.node = e.dom_root|};
    e "Nl_rt.Ui_test_env.now" [ "Nl_rt.Ui_test_env.t" ]
      {|let now (e : t) : float = e.clock|};
    e "Nl_rt.Ui_test_env.online" [ "Nl_rt.Ui_test_env.t" ]
      {|let online (e : t) : bool = e.is_online|};
    e "Nl_rt.Ui_test_env.trace" [ "Nl_rt.Ui_test_env.t" ]
      {|let trace (e : t) (line : string) : unit = e.lines <- line :: e.lines|};
    e "Nl_rt.Ui_test_env.console" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.trace" ]
      {|let console (e : t) (m : string) : unit = trace e ("log " ^ m)|};
    e "Nl_rt.Ui_test_env.log" [ "Nl_rt.Ui_test_env.t" ]
      {|let log (e : t) : string list = Stdlib.List.rev e.lines|};
    e "Nl_rt.Ui_test_env.issue" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui.request"; "Nl_rt.Ui.reply" ]
      {|let issue (e : t) (req : Ui.request) (k : Ui.reply -> unit) : int =
  e.next_fetch <- e.next_fetch + 1;
  e.fetches <- e.fetches @ [ (e.next_fetch, req, k, `Pending) ];
  e.next_fetch|};
    e "Nl_rt.Ui_test_env.abort" [ "Nl_rt.Ui_test_env.t" ]
      {|let abort (e : t) (n : int) : unit =
  e.fetches <- Stdlib.List.map (fun (m, r, k, s) -> if m = n && s = `Pending then (m, r, k, `Aborted) else (m, r, k, s)) e.fetches|};
    e "Nl_rt.Ui_test_env.complete" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui.reply"; "Nl_rt.Ui_test_env.trace" ]
      {|let complete (e : t) (n : int) (reply : Ui.reply) : unit =
  match Stdlib.List.find_opt (fun (m, _, _, _) -> m = n) e.fetches with
  | Some (_, _, _, `Aborted) -> trace e ("dropped stale key #" ^ Stdlib.string_of_int n)
  | Some (_, _, k, `Pending) ->
      e.fetches <- Stdlib.List.map (fun (m, r, k, s) -> if m = n then (m, r, k, `Done) else (m, r, k, s)) e.fetches;
      k reply
  | Some (_, _, _, `Done) | None -> trace e ("respond #" ^ Stdlib.string_of_int n ^ ": not pending")|};
    e "Nl_rt.Ui_test_env.pending" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui.request"; "Nl_rt.Ui.meth_name" ]
      {|let pending (e : t) : (int * string) list =
  Stdlib.List.filter_map
    (fun (n, (r : Ui.request), _, s) -> if s = `Pending then Some (n, Ui.meth_name r.Ui.meth ^ " " ^ r.Ui.url) else None)
    e.fetches|};
    e "Nl_rt.Ui_test_env.request_text" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui.request"; "Nl_rt.Ui.meth_name" ]
      {|let request_text (e : t) (n : int) : string option =
  Stdlib.List.find_map
    (fun (m, (r : Ui.request), _, s) ->
      if m = n && s = `Pending then
        let head = Ui.meth_name r.Ui.meth ^ " " ^ r.Ui.url in
        let hs = Stdlib.List.map (fun (k, v) -> k ^ ": " ^ v) r.Ui.headers in
        let body = match r.Ui.body with Some b -> [ ""; b ] | None -> [] in
        Some (Stdlib.String.concat "\n" ((head :: hs) @ body))
      else None)
    e.fetches|};
    e "Nl_rt.Ui_test_env.fresh_id" [ "Nl_rt.Ui_test_env.t" ]
      {|let fresh_id (e : t) : int =
  e.next_id <- e.next_id + 1;
  e.next_id|};
    e "Nl_rt.Ui_test_env.arm" [ "Nl_rt.Ui_test_env.t" ]
      {|let arm (e : t) (due : float) (id : int) (fn : unit -> unit) (every : int option) : unit =
  e.seq <- e.seq + 1;
  e.timers <- e.timers @ [ (due, e.seq, id, fn, every) ]|};
    e "Nl_rt.Ui_test_env.set_timer" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.fresh_id"; "Nl_rt.Ui_test_env.arm" ]
      {|let set_timer (e : t) (ms : int) (fn : unit -> unit) : int =
  let id = fresh_id e in
  arm e (e.clock +. Stdlib.Float.of_int (Stdlib.max 0 ms)) id fn None;
  id|};
    e "Nl_rt.Ui_test_env.set_interval" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.fresh_id"; "Nl_rt.Ui_test_env.arm" ]
      {|let set_interval (e : t) (ms : int) (fn : unit -> unit) : int =
  let id = fresh_id e in
  let ms = Stdlib.max 1 ms in
  arm e (e.clock +. Stdlib.Float.of_int ms) id fn (Some ms);
  id|};
    e "Nl_rt.Ui_test_env.clear" [ "Nl_rt.Ui_test_env.t" ]
      {|let clear (e : t) (id : int) : unit = e.timers <- Stdlib.List.filter (fun (_, _, i, _, _) -> i <> id) e.timers|};
    e "Nl_rt.Ui_test_env.advance" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.clear" ]
      {|let advance (e : t) (ms : int) : unit =
  let target = e.clock +. Stdlib.Float.of_int (Stdlib.max 0 ms) in
  let armed = e.seq in
  let earlier (d1, s1, _, _, _) (d2, s2, _, _, _) = d1 < d2 || (d1 = d2 && s1 < s2) in
  let rec go () =
    let next =
      Stdlib.List.fold_left
        (fun acc tm ->
          let d, s, _, _, _ = tm in
          if d > target || s > armed then acc else match acc with Some best when earlier best tm -> acc | _ -> Some tm)
        None e.timers
    in
    match next with
    | None -> ()
    | Some (d, s, id, fn, every) ->
        clear e id;
        e.clock <- Stdlib.Float.max e.clock d;
        (match every with Some p -> e.timers <- e.timers @ [ (d +. Stdlib.Float.of_int p, s, id, fn, every) ] | None -> ());
        fn ();
        go ()
  in
  go ();
  e.clock <- Stdlib.Float.max e.clock target|};
    e "Nl_rt.Ui_test_env.listen" [ "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.fresh_id" ]
      {|let listen (e : t) (name : string) (f : string option -> unit) : int =
  let id = fresh_id e in
  e.listeners <- e.listeners @ [ (id, name, f) ];
  id|};
    e "Nl_rt.Ui_test_env.unlisten" [ "Nl_rt.Ui_test_env.t" ]
      {|let unlisten (e : t) (id : int) : unit = e.listeners <- Stdlib.List.filter (fun (i, _, _) -> i <> id) e.listeners|};
    e "Nl_rt.Ui_test_env.fire_event" [ "Nl_rt.Ui_test_env.t" ]
      {|let fire_event (e : t) (name : string) (payload : string) : unit =
  let removed = "storage-removed:" and stored = "storage:" in
  let after p = Stdlib.String.sub name (Stdlib.String.length p) (Stdlib.String.length name - Stdlib.String.length p) in
  let target, v =
    if Stdlib.String.starts_with ~prefix:removed name then (
      let k = after removed in
      e.storage <- Stdlib.List.remove_assoc k e.storage;
      (stored ^ k, None))
    else (
      if Stdlib.String.starts_with ~prefix:stored name then e.storage <- (after stored, payload) :: Stdlib.List.remove_assoc (after stored) e.storage;
      if name = "online" then e.is_online <- payload = "true";
      (name, Some payload))
  in
  Stdlib.List.iter (fun (_, n, f) -> if n = target then f v) e.listeners|};
    e "Nl_rt.Ui_test_env.storage_set" [ "Nl_rt.Ui_test_env.t" ]
      {|let storage_set (e : t) (k : string) (v : string) : unit = e.storage <- (k, v) :: Stdlib.List.remove_assoc k e.storage|};
    e "Nl_rt.Ui_test_env.storage_remove" [ "Nl_rt.Ui_test_env.t" ]
      {|let storage_remove (e : t) (k : string) : unit = e.storage <- Stdlib.List.remove_assoc k e.storage|};
    e "Nl_rt.Ui_test_env.replace_url" [ "Nl_rt.Ui_test_env.t" ]
      {|let replace_url (e : t) (u : string) : unit = e.url <- u|};
    e "Nl_rt.Ui_test_env.navigate" [ "Nl_rt.Ui_test_env.t" ]
      {|let navigate (e : t) (u : string) : unit = e.url <- u|};
    e "Nl_rt.Ui_test_env.focus" [ "Nl_rt.Ui_test_env.t" ]
      {|let focus (e : t) (id : string) : unit = e.focused <- Some id|};
    e "Nl_rt.Ui_test.R" [ "Nl_rt.Ui_runtime.Make"; "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.Dom"; "Nl_rt.Ui_test_env.root"; "Nl_rt.Ui_test_env.now"; "Nl_rt.Ui_test_env.online"; "Nl_rt.Ui_test_env.issue"; "Nl_rt.Ui_test_env.abort"; "Nl_rt.Ui_test_env.set_timer"; "Nl_rt.Ui_test_env.set_interval"; "Nl_rt.Ui_test_env.clear"; "Nl_rt.Ui_test_env.listen"; "Nl_rt.Ui_test_env.unlisten"; "Nl_rt.Ui_test_env.storage_set"; "Nl_rt.Ui_test_env.storage_remove"; "Nl_rt.Ui_test_env.replace_url"; "Nl_rt.Ui_test_env.navigate"; "Nl_rt.Ui_test_env.focus"; "Nl_rt.Ui_test_env.console"; "Nl_rt.Ui_test_env.trace" ]
      {|module R = Ui_runtime.Make (Ui_test_env)|};
    t "Nl_rt.Ui_test.t" [ "Nl_rt.Ui_test_env.t" ]
      {|type ('w, 'a) t = { get : unit -> 'w; put : 'a -> unit; env : Ui_test_env.t; mutable pressed : (int * int list) option } [@@warning "-69"]|};
    e "Nl_rt.Ui_test.start" [ "Nl_rt.Ui_test.R"; "Nl_rt.Ui_test.t"; "Nl_rt.Ui.program"; "Nl_rt.Ui_test_env.create" ]
      {|let start (p : ('w, 'a) Ui.program) : ('w, 'a) t =
  let r = R.start (Ui_test_env.create ()) p in
  { get = (fun () -> R.world r); put = R.dispatch r; env = R.env r; pressed = None }|};
    e "Nl_rt.Ui_test.send" [ "Nl_rt.Ui_test.t" ]
      {|let send (t : ('w, 'a) t) (a : 'a) : ('w, 'a) t =
  t.put a;
  t|};
    e "Nl_rt.Ui_test.respond" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.complete"; "Nl_rt.Outcome.t"; "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.reply_of_outcome" ]
      {|let respond (t : ('w, 'a) t) (n : int) (o : (Ui.response, Ui.error) Outcome.t) : ('w, 'a) t =
  Ui_test_env.complete t.env n (Ui.reply_of_outcome o);
  t|};
    e "Nl_rt.Ui_test.tick" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.advance" ]
      {|let tick (t : ('w, 'a) t) (ms : int) : ('w, 'a) t =
  Ui_test_env.advance t.env ms;
  t|};
    e "Nl_rt.Ui_test.fire" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.fire_event" ]
      {|let fire (t : ('w, 'a) t) (name : string) (payload : string) : ('w, 'a) t =
  Ui_test_env.fire_event t.env name payload;
  t|};
    e "Nl_rt.Ui_test.at_element" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_test_env.trace"; "Nl_rt.Ui_test_env.root"; "Nl_rt.Ui_fake_dom.find_by_id"; "Nl_rt.Ui_fake_dom.is_disabled" ]
      {|let at_element (t : ('w, 'a) t) (verb : string) (id : string) (act : Ui_fake_dom.node -> string option) : ('w, 'a) t =
  let say m = Ui_test_env.trace t.env (verb ^ " #" ^ id ^ ": " ^ m) in
  (match Ui_fake_dom.find_by_id (Ui_test_env.root t.env) id with
  | None -> say "no element"
  | Some n when Ui_fake_dom.is_disabled n -> say "disabled"
  | Some n -> ( match act n with Some m -> say m | None -> ()));
  t|};
    e "Nl_rt.Ui_test.on_element" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.fire"; "Nl_rt.Ui_test.at_element" ]
      {|let on_element (t : ('w, 'a) t) (verb : string) (id : string) (ev : string) (e : Ui_fake_dom.event) (before : Ui_fake_dom.node -> string option) : ('w, 'a) t =
  at_element t verb id (fun n -> match before n with Some m -> Some m | None -> if Ui_fake_dom.fire n ev e then None else Some "no handler")|};
    e "Nl_rt.Ui_test.click" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_test.on_element" ]
      {|let click (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  on_element t "click" id "click" { Ui_fake_dom.value = ""; fields = []; prevented = false } (fun _ -> None)|};
    e "Nl_rt.Ui_test.press" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.node_id"; "Nl_rt.Ui_fake_dom.ancestor_ids"; "Nl_rt.Ui_test.at_element" ]
      {|let press (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  t.pressed <- None;
  at_element t "press" id (fun n ->
      t.pressed <- Some (Ui_fake_dom.node_id n, Ui_fake_dom.ancestor_ids n);
      None)|};
    e "Nl_rt.Ui_test.release" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_test_env.trace"; "Nl_rt.Ui_fake_dom.node_id"; "Nl_rt.Ui_fake_dom.find_click_ancestor"; "Nl_rt.Ui_fake_dom.fire"; "Nl_rt.Ui_fake_dom.label"; "Nl_rt.Ui_test.on_element" ]
      {|let release (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  match t.pressed with
  | None ->
      Ui_test_env.trace t.env ("release #" ^ id ^ ": nothing pressed");
      t
  | Some (nid, among) ->
      t.pressed <- None;
      let e = { Ui_fake_dom.value = ""; fields = []; prevented = false } in
      on_element t "release" id "click" e (fun n ->
          if Ui_fake_dom.node_id n = nid then None
          else
            match Ui_fake_dom.find_click_ancestor among n with
            | None -> Some "pressed node replaced; no handler"
            | Some a ->
                ignore (Ui_fake_dom.fire a "click" e);
                Some ("pressed node replaced; click on " ^ Ui_fake_dom.label a))|};
    e "Nl_rt.Ui_test.input" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.set_property"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_test.on_element" ]
      {|let input (t : ('w, 'a) t) (id : string) (v : string) : ('w, 'a) t =
  on_element t "input" id "input" { Ui_fake_dom.value = v; fields = []; prevented = false } (fun n ->
      Ui_fake_dom.set_property n (Ui.P_value v);
      None)|};
    e "Nl_rt.Ui_test.select" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.is_select"; "Nl_rt.Ui_fake_dom.has_option"; "Nl_rt.Ui_fake_dom.set_property"; "Nl_rt.Ui.prop"; "Nl_rt.Ui_test.on_element" ]
      {|let select (t : ('w, 'a) t) (id : string) (v : string) : ('w, 'a) t =
  on_element t "select" id "change" { Ui_fake_dom.value = v; fields = []; prevented = false } (fun n ->
      if not (Ui_fake_dom.is_select n) then Some "not a select"
      else if Ui_fake_dom.has_option n v then (
        Ui_fake_dom.set_property n (Ui.P_value v);
        None)
      else Some ("no option \"" ^ v ^ "\""))|};
    e "Nl_rt.Ui_test.submit" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.find_by_id"; "Nl_rt.Ui_fake_dom.omitted_fields"; "Nl_rt.Ui_test_env.root"; "Nl_rt.Ui_test.on_element" ]
      {|let submit (t : ('w, 'a) t) (id : string) (fields : (string * string) list) : ('w, 'a) t =
  let omitted = match Ui_fake_dom.find_by_id (Ui_test_env.root t.env) id with Some n -> Ui_fake_dom.omitted_fields n | None -> [] in
  let fields = Stdlib.List.filter (fun (k, _) -> not (Stdlib.List.mem k omitted)) fields in
  on_element t "submit" id "submit" { Ui_fake_dom.value = ""; fields; prevented = false } (fun _ -> None)|};
    e "Nl_rt.Ui_test.world" [ "Nl_rt.Ui_test.t" ]
      {|let world (t : ('w, 'a) t) : 'w = t.get ()|};
    e "Nl_rt.Ui_test.html" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_fake_dom.to_html"; "Nl_rt.Ui_test_env.root" ]
      {|let html (t : ('w, 'a) t) : string = Ui_fake_dom.to_html (Ui_test_env.root t.env)|};
    e "Nl_rt.Ui_test.pending" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.pending" ]
      {|let pending (t : ('w, 'a) t) : (int * string) list = Ui_test_env.pending t.env|};
    e "Nl_rt.Ui_test.request_text" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.request_text" ]
      {|let request_text (t : ('w, 'a) t) (n : int) : string option = Ui_test_env.request_text t.env n|};
    e "Nl_rt.Ui_test.log" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.log" ]
      {|let log (t : ('w, 'a) t) : string list = Ui_test_env.log t.env|};
    e "Nl_rt.Ui_test.response" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.make_response" ]
      {|let response (status : int) (body : string) : Ui.response = Ui.make_response status [] body|};
    e "Nl_rt.Ui_test.stop" [ "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.clear"; "Nl_rt.Ui_test_env.unlisten" ]
      {|let stop (t : ('w, 'a) t) : unit =
  Stdlib.List.iter (fun (_, _, id, _, _) -> Ui_test_env.clear t.env id) t.env.Ui_test_env.timers;
  Stdlib.List.iter (fun (id, _, _) -> Ui_test_env.unlisten t.env id) t.env.Ui_test_env.listeners|};
    t "Nl_rt.Route_ui.kind" []
      {|  type kind = Path | Query | Body|};
    t "Nl_rt.Route_ui.failure" []
      {|  type failure = Bad_params of string | No_route | Method_not_allowed | Server_error | Decode of string|};
    t "Nl_rt.Route_ui.t" [ "Nl_rt.Ui.meth"; "Nl_rt.Route_core.seg"; "Nl_rt.Route_core.params"; "Nl_rt.Route_core.field"; "Nl_rt.Route_ui.kind" ]
      {|  type ('p, 'r, 'j) t = {
    meth : Ui.meth;
    pattern : string;
    segs : Route_core.seg list;
    params : 'p Route_core.params;
    kinds : (Route_core.field * kind) list;
    enc : 'r -> string;
    dec : 'j -> ('r, string) result;
    parse : string -> 'j option;
  }
  [@@warning "-69"]|};
    e "Nl_rt.Route_ui.body_method" [ "Nl_rt.Ui.meth" ]
      {|  let body_method (m : Ui.meth) = match m with Ui.Post | Ui.Put | Ui.Patch -> true | Ui.Get | Ui.Head | Ui.Delete -> false|};
    e "Nl_rt.Route_ui.kinds_of" [ "Nl_rt.Route_ui.body_method"; "Nl_rt.Ui.meth"; "Nl_rt.Route_core.seg"; "Nl_rt.Route_core.field"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.json"; "Nl_rt.Route_ui.kind" ]
      {|  let kinds_of (m : Ui.meth) (segs : Route_core.seg list) (fields : Route_core.field list) =
    let named n = Stdlib.List.exists (fun (f : Route_core.field) -> f.Route_core.name = n) fields in
    let in_path (f : Route_core.field) = Stdlib.List.exists (fun s -> s = Route_core.Param f.Route_core.name) segs in
    match Stdlib.List.find_opt (fun s -> match s with Route_core.Param n -> not (named n) | Route_core.Lit _ -> false) segs with
    | Some (Route_core.Param n) -> Error ("`:" ^ n ^ "` names no field of the params")
    | Some (Route_core.Lit _) | None ->
        let rec go acc fs =
          match fs with
          | [] -> Ok (Stdlib.List.rev acc)
          | (f : Route_core.field) :: rest ->
              if in_path f then
                if f.Route_core.is_list || f.Route_core.shape.Route_core.json = Route_core.Raw then
                  Error ("field " ^ f.Route_core.name ^ " is in the path: a segment is one int, bool, text, date or enum value")
                else go ((f, Path) :: acc) rest
              else if body_method m then go ((f, Body) :: acc) rest
              else if f.Route_core.shape.Route_core.json = Route_core.Raw then
                Error ("field " ^ f.Route_core.name ^ " is a JSON body value: a GET, HEAD or DELETE route takes path and query values only")
              else go ((f, Query) :: acc) rest
        in
        go [] fields|};
    e "Nl_rt.Route_ui.make" [ "Nl_rt.abort"; "Nl_rt.Ui.meth"; "Nl_rt.Route_core.params"; "Nl_rt.Route_core.parse_pattern"; "Nl_rt.Route_ui.kinds_of"; "Nl_rt.Route_ui.t" ]
      {|  let make ~(parse : string -> 'j option) (m : Ui.meth) (pattern : string) (params : 'p Route_core.params) (enc : 'r -> string)
      (dec : 'j -> ('r, [< `Json_error of string ]) result) : ('p, 'r, 'j) t =
    match Route_core.parse_pattern pattern with
    | Error e -> abort ("nl: Route.make: " ^ e)
    | Ok segs -> (
        match kinds_of m segs params.Route_core.fields with
        | Error e ->
            abort
              ("nl: Route.make: " ^ e
             ^ " (route: params not visible to the checker; pass the derived `P-route-params` value directly)")
        | Ok kinds ->
            let dec j = match dec j with Ok r -> Ok r | Error (`Json_error e) -> Error e in
            { meth = m; pattern; segs; params; kinds; enc; dec; parse })|};
    e "Nl_rt.Route_ui.pct" []
      {|  let pct (s : string) =
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let hex = "0123456789ABCDEF" in
    Stdlib.String.iter
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Stdlib.Buffer.add_char b c
        | _ ->
            let k = Stdlib.Char.code c in
            Stdlib.Buffer.add_char b '%';
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (k lsr 4));
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (k land 15)))
      s;
    Stdlib.Buffer.contents b|};
    e "Nl_rt.Route_ui.values" []
      {|  let values (texts : (string * string list) list) (wire : string) = match Stdlib.List.assoc_opt wire texts with Some l -> l | None -> []|};
    e "Nl_rt.Route_ui.json_number" []
      {|  let json_number (s : string) =
    let n = Stdlib.String.length s in
    let digit i = i < n && Stdlib.String.get s i >= '0' && Stdlib.String.get s i <= '9' in
    let rec digits i = if digit i then digits (i + 1) else i in
    let at i c = i >= 0 && i < n && Stdlib.String.get s i = c in
    let i = if at 0 '-' then 1 else 0 in
    let i = if at i '0' then i + 1 else if digit i then digits i else -1 in
    let i = if at i '.' then if digit (i + 1) then digits (i + 1) else -1 else i in
    let i = if at i 'e' || at i 'E' then (let j = if at (i + 1) '+' || at (i + 1) '-' then i + 2 else i + 1 in if digit j then digits j else -1) else i in
    i = n && (match Stdlib.float_of_string_opt s with Some x -> Stdlib.Float.is_finite x | None -> false)|};
    e "Nl_rt.Route_ui.body_json" [ "Nl_rt.abort"; "Nl_rt.Route_ui.json_number"; "Nl_rt.Json_write.obj"; "Nl_rt.Json_write.string"; "Nl_rt.Json_write.array"; "Nl_rt.Json_write.null"; "Nl_rt.Route_core.field"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.json"; "Nl_rt.Route_ui.kind"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.values" ]
      {|  let body_json (r : ('p, 'r, 'j) t) (texts : (string * string list) list) =
    Json_write.obj
      (Stdlib.List.filter_map
         (fun ((f : Route_core.field), k) ->
           if k <> Body then None
           else
             let refuse what = abort ("nl: Route.fetch: field " ^ f.Route_core.wire ^ " of the params encoder is not " ^ what) in
             let one s =
               match f.Route_core.shape.Route_core.json with
               | Route_core.Str -> Json_write.string s
               | Route_core.Num -> if json_number s then s else refuse "a finite JSON number"
               | Route_core.Bool -> if s = "true" || s = "false" then s else refuse "true or false"
               | Route_core.Raw -> if r.parse s <> None then s else refuse "strict JSON text"
             in
             let vs = values texts f.Route_core.wire in
             Some (f.Route_core.wire, if f.Route_core.is_list then Json_write.array (Stdlib.List.map one vs) else match vs with [ s ] -> one s | _ -> Json_write.null))
         r.kinds)|};
    e "Nl_rt.Route_ui.request" [ "Nl_rt.Ui.request"; "Nl_rt.Ui.with_method"; "Nl_rt.Ui.with_header"; "Nl_rt.Ui.with_body"; "Nl_rt.Route_core.seg"; "Nl_rt.Route_core.params"; "Nl_rt.Route_core.field"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.json"; "Nl_rt.Route_ui.kind"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.values"; "Nl_rt.Route_ui.pct"; "Nl_rt.Route_ui.body_method"; "Nl_rt.Route_ui.body_json" ]
      {|  let request (r : ('p, 'r, 'j) t) (p : 'p) : Ui.request =
    let texts = r.params.Route_core.encode p in
    let wire n = match Stdlib.List.find_opt (fun ((f : Route_core.field), _) -> f.Route_core.name = n) r.kinds with Some (f, _) -> f.Route_core.wire | None -> n in
    let seg s = match s with Route_core.Lit l -> l | Route_core.Param n -> (match values texts (wire n) with [ v ] -> pct v | _ -> "") in
    let path = "/" ^ Stdlib.String.concat "/" (Stdlib.List.map seg r.segs) in
    let query =
      Stdlib.List.concat_map
        (fun ((f : Route_core.field), k) -> if k <> Query then [] else Stdlib.List.map (fun v -> pct f.Route_core.wire ^ "=" ^ pct v) (values texts f.Route_core.wire))
        r.kinds
    in
    let url = if query = [] then path else path ^ "?" ^ Stdlib.String.concat "&" query in
    let req = Ui.with_method r.meth (Ui.request url) in
    if body_method r.meth then Ui.with_body (body_json r texts) (Ui.with_header "Content-Type" "application/json" req) else req|};
    e "Nl_rt.Route_ui.failure_of" [ "Nl_rt.Route_core.code"; "Nl_rt.Route_ui.failure" ]
      {|  let failure_of (code : Route_core.code) (text : string) =
    match code with
    | Route_core.Bad_params | Route_core.Unsupported_media -> Bad_params text
    | Route_core.No_route -> No_route
    | Route_core.Method_not_allowed -> Method_not_allowed
    | Route_core.Server_error -> Server_error|};
    e "Nl_rt.Route_ui.reply" [ "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.failure" ]
      {|  let reply (r : ('p, 'r, 'j) t) (text : string) =
    match r.parse text with None -> Error (Decode "the reply is not JSON") | Some j -> (match r.dec j with Ok v -> Ok v | Error m -> Error (Decode m))|};
    e "Nl_rt.Route_ui.decode" [ "Nl_rt.Route_core.error_of_json"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.failure"; "Nl_rt.Route_ui.failure_of"; "Nl_rt.Route_ui.reply" ]
      {|  let decode (r : ('p, 'r, 'j) t) (text : string) : ('r, failure) result =
    match Route_core.error_of_json text with Some (code, t) -> Error (failure_of code t) | None -> reply r text|};
    e "Nl_rt.Route_ui.of_response" [ "Nl_rt.Ui.response"; "Nl_rt.Ui.status_of"; "Nl_rt.Ui.body_of"; "Nl_rt.Route_core.error_of_json"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.failure"; "Nl_rt.Route_ui.failure_of"; "Nl_rt.Route_ui.reply" ]
      {|  let of_response (r : ('p, 'r, 'j) t) (resp : Ui.response) : ('r, failure) result =
    let status = Ui.status_of resp in
    if status = 200 then reply r (Ui.body_of resp)
    else
      match Route_core.error_of_json (Ui.body_of resp) with
      | Some (code, t) -> Error (failure_of code t)
      | None -> if status >= 500 then Error Server_error else Error (Decode ("status " ^ Stdlib.string_of_int status))|};
    e "Nl_rt.Route_ui.settle" [ "Nl_rt.Ui.settle"; "Nl_rt.Ui.slot"; "Nl_rt.Ui.response"; "Nl_rt.Ui.error"; "Nl_rt.Outcome.t"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.failure"; "Nl_rt.Route_ui.of_response" ]
      {|  let settle (r : ('p, 'r, 'j) t) (slot : ('k, ('r, failure) result) Ui.slot) (k : 'k) (o : (Ui.response, Ui.error) Outcome.t) =
    Ui.settle slot k o (fun resp -> Ok (of_response r resp))|};
    e "Nl_rt.Route_ui.one_json" []
      {|  let one_json ~(parse : string -> 'j option) (dec : 'j -> ('v, [< `Json_error of string ]) result) (wire : string) (vs : string list) =
    match vs with
    | [ s ] -> (
        match parse s with
        | None -> Error (wire ^ ": expected JSON")
        | Some j -> (match dec j with Ok v -> Ok v | Error (`Json_error m) -> Error (wire ^ ": " ^ m)))
    | [] -> Error (wire ^ ": missing")
    | _ -> Error (wire ^ ": repeated")|};
    t "Nl_rt.Guard.t" []
      {|type 'a t = { m : Mutex.t; v : 'a ref; level : int; mutable poisoned : bool } [@@warning "-69"]|};
    e "Nl_rt.Guard.Lock_order" []
      {|exception Lock_order of string|};
    e "Nl_rt.Guard.held" []
      {|let held : int list Domain.DLS.key = Domain.DLS.new_key (fun () -> [])|};
    e "Nl_rt.Guard.poisons" []
      {|let poisons : (exn -> bool) ref = ref (fun _ -> false)|};
    e "Nl_rt.Guard.on_poisoned" []
      {|let on_poisoned : (string -> unit) ref = ref (fun _ -> ())|};
    e "Nl_rt.Guard.create" ["Nl_rt.Guard.t"]
      {|let create ?(level = 0) (init : unit -> 'a) : 'a t = { m = Mutex.create (); v = ref (init ()); level; poisoned = false }|};
    e "Nl_rt.Guard.enter" ["Nl_rt.Guard.t"; "Nl_rt.Guard.Lock_order"; "Nl_rt.Guard.held"]
      {|let enter g =
  if g.level > 0 then begin
    (match Domain.DLS.get held with
     | h :: _ when g.level <= h ->
         raise
           (Lock_order
              (Printf.sprintf "nl: lock order: level %d taken inside a level %d section (levels must strictly increase)" g.level h))
     | _ -> ());
    Domain.DLS.set held (g.level :: Domain.DLS.get held)
  end|};
    e "Nl_rt.Guard.leave" ["Nl_rt.Guard.t"; "Nl_rt.Guard.held"]
      {|let leave g = if g.level > 0 then match Domain.DLS.get held with _ :: rest -> Domain.DLS.set held rest | [] -> ()|};
    e "Nl_rt.Guard.with_level" ["Nl_rt.Guard.enter"; "Nl_rt.Guard.leave"]
      {|let with_level g f =
  enter g;
  Fun.protect ~finally:(fun () -> leave g) f|};
    e "Nl_rt.Guard.poisoned_message" []
      {|let poisoned_message = "nl: Mutex: guard poisoned by an earlier abort"|};
    e "Nl_rt.Guard.locked" ["Nl_rt.Guard.t"; "Nl_rt.Guard.poisons"; "Nl_rt.Guard.on_poisoned"; "Nl_rt.Guard.poisoned_message"]
      {|let locked g f =
  if g.poisoned then (
    !on_poisoned poisoned_message;
    failwith poisoned_message);
  try f () with e ->
    if !poisons e then g.poisoned <- true;
    raise e|};
    e "Nl_rt.Guard.with_lock" ["Nl_rt.Guard.t"; "Nl_rt.Guard.with_level"; "Nl_rt.Guard.locked"]
      {|let with_lock g f = with_level g (fun () -> Mutex.protect g.m (fun () -> locked g (fun () -> f !(g.v))))|};
    e "Nl_rt.Guard.swap_lock" ["Nl_rt.Guard.t"; "Nl_rt.Guard.with_level"; "Nl_rt.Guard.locked"]
      {|let swap_lock g f =
  with_level g (fun () ->
      Mutex.protect g.m (fun () ->
          locked g (fun () ->
              let v', r = f !(g.v) in
              g.v := v';
              r)))|};
    t "Nl_rt.Lazy_cell.t" [] {|type 'a t = { m : Mutex.t; mutable v : 'a option; f : unit -> 'a } [@@warning "-69"]|};
    e "Nl_rt.Lazy_cell.cell" [ "Nl_rt.Lazy_cell.t" ] {|let cell (f : unit -> 'a) : 'a t = { m = Mutex.create (); v = None; f }|};
    e "Nl_rt.Lazy_cell.force" [ "Nl_rt.Lazy_cell.t" ]
      {|let force c =
  Mutex.protect c.m (fun () ->
      match c.v with
      | Some v -> v
      | None ->
          let v = c.f () in
          c.v <- Some v;
          v)|} ]


(* the Nl_rt types module mode spells by their native concrete type, as
   Rt_inline_eio.types does Nl_rt_eio's, since the emitted .mli cannot name the .ml's inlined Nl_rt. An instant and a
   duration are a [Wide.t], an [int] natively, and module mode is native only; under --allow-runtime the [int] is
   still the library's [Nl_rt.Time.instant] *)
let types = [ ("Nl_rt.Time.instant", "int"); ("Nl_rt.Time.duration", "int") ]

let heads = [ "Nl_rt."; "Nl_rt_eio." ]

(* every Nl_rt.… / Nl_rt_eio.… reference not preceded by an identifier character: the maximal run of
   [A-Za-z0-9_'.] from the head, trailing dots trimmed; unique, in first-appearance order *)
let symbols_of_text s =
  let n = String.length s in
  let starts_at i h = i + String.length h <= n && String.sub s i (String.length h) = h in
  let rec run j = if j < n && (is_ident_char s.[j] || s.[j] = '.') then run (j + 1) else j in
  let rec trim j i = if j > i && s.[j - 1] = '.' then trim (j - 1) i else j in
  let rec go i acc =
    if i >= n then List.rev acc
    else if (i = 0 || not (is_ident_char s.[i - 1])) && List.exists (starts_at i) heads then
      let j = run i in
      let sym = String.sub s i (trim j i - i) in
      go j (if List.mem sym acc then acc else sym :: acc)
    else go (i + 1) acc
  in
  go 0 []

(* The entries a symbol stands for: its [`Value] entries, or its [`Type] entry when it names only a
   type. A symbol may name a type and a value. In Nl_rt_eio (buf_read) a reference is to the value, and
   such a type is never inlined (module mode prints its concrete type, Rt_inline_eio.types). Nl_rt has no
   equations, so there (Nl_rt.Ui.request, fetch, attr) the symbol stands for both, as module
   mode cannot tell a type reference from a value reference. A constructor of a [`Definition]
   (Nl_rt_eio.Missing), or of a variant [`Type] (Nl_rt.Ui.Idle), stands for its entry. *)
let entries_of tbl sym =
  let prefix e = String.sub e.sym 0 (String.rindex e.sym '.' + 1) in
  let es = List.filter (fun e -> e.sym = sym || List.exists (fun c -> prefix e ^ c = sym) (ctors_of e)) tbl in
  match List.filter (fun e -> e.kind = `Value) es with
  | [] -> es
  | vs -> if String.starts_with ~prefix:"Nl_rt." sym then es else vs

(* the symbols of [tbl] reachable from [syms] through [deps], in [tbl] order *)
let closure_in tbl syms =
  let entries = entries_of tbl in
  let rec grow set =
    let set' =
      List.fold_left
        (fun acc sym ->
          List.fold_left
            (fun acc e -> List.fold_left (fun acc d -> if List.mem d acc then acc else d :: acc) acc e.deps)
            acc (entries sym))
        set set
    in
    if List.length set' = List.length set then set else grow set'
  in
  let set = grow (List.sort_uniq compare (List.concat_map (fun s -> List.map (fun e -> e.sym) (entries s)) syms)) in
  List.rev (List.fold_left (fun acc e -> if List.mem e.sym set && not (List.mem e.sym acc) then e.sym :: acc else acc) [] tbl)

let closure syms = closure_in table syms

(* Nl_rt.String.x -> Some "String"; Nl_rt.Bounded.Cache.x -> Some "Bounded"; Nl_rt.div -> None *)
let submodule sym = match String.split_on_char '.' sym with _ :: m :: _ :: _ -> Some m | _ -> None

(* the module nested in a submodule (Nl_rt.Bounded.Cache, Nl_rt.Bounded.Queue):
   Nl_rt.Bounded.Cache.x -> Some "Cache"; Nl_rt.Bounded.stamp, Nl_rt.String.x -> None. One level only: a
   deeper symbol would print in the wrong module, so it is refused *)
let inner sym =
  match String.split_on_char '.' sym with
  | [ _; _; i; _ ] -> Some i
  | _ :: _ :: _ :: _ :: _ :: _ -> invalid_arg ("Rt_inline.inner: nested more than one level: " ^ sym)
  | _ -> None

(* the maximal runs of [l] sharing [key], in order *)
let runs key l =
  List.fold_right
    (fun e gs -> match gs with (k, es) :: gs when k = key e -> (k, e :: es) :: gs | gs -> (key e, [ e ]) :: gs)
    l []

(* [module <name> = struct .. end] of the entries of [tbl] in the closed set [syms], in table order,
   each maximal run sharing a submodule wrapped in it, type entries first in each run; "" for none.
   Inside a submodule, each maximal run sharing a nested module is wrapped in it (its types first), and
   the submodule's own type entries print before its values and nested modules. *)
let body_in tbl syms =
  let entries = List.filter (fun e -> List.mem e.sym syms && List.memq e (entries_of tbl e.sym)) tbl in
  if entries = [] then ""
  else
    let types_first es = let types, values = List.partition (fun e -> e.kind <> `Value) es in types @ values in
    let wrap name body = "module " ^ name ^ " = struct\n" ^ body ^ "\nend" in
    let texts es = String.concat "\n\n" (List.map (fun e -> e.text) (types_first es)) in
    let block (m, es) =
      match m with
      | None -> texts es
      | Some m ->
          let units =
            List.map (function None, es -> (List.for_all (fun e -> e.kind <> `Value) es, texts es) | Some i, es -> (false, wrap i (texts es))) (runs (fun e -> inner e.sym) es)
          in
          let types, rest = List.partition fst units in
          wrap m (String.concat "\n\n" (List.map snd (types @ rest)))
    in
    String.concat "\n\n" (List.map block (runs (fun e -> submodule e.sym) entries))

let module_text_in ~name tbl syms =
  match body_in tbl syms with "" -> "" | body -> "module " ^ name ^ " = struct\n" ^ body ^ "\nend"

let module_text syms = module_text_in ~name:"Nl_rt" table syms

(* The runtime a Melange program is compiled against (the build prints [melange_text] into a
   generated nl_rt_core.ml): the whole table but the native-only parts, each entry's [mel] variant in
   place of its text. Sql and Req.text_to_sql are refused by Target_check under melange (Sha256 and
   Idem are over Int32 and strings, so they compile there; Sha512 is over Int64, which melange
   emulates); Time is written over Wide, so it compiles there too, bar its SQL hooks; Decimal's shared
   text is 32-bit safe and its wide-bound parsers and mul_div_floor have mel variants, so it compiles
   there bar its SQL hooks (of_sql and the alias hooks); Guard and Lazy_cell are over Mutex;
   Ui_fake_dom, Ui_test_env and Ui_test are the native UI test doubles. *)
let ocaml_only sym =
  sym = "Nl_rt.Req.text_to_sql"
  || List.mem sym
       [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.cents_to_sql"; "Nl_rt.Decimal.cents_of_sql"; "Nl_rt.Decimal.pnl_to_sql";
         "Nl_rt.Decimal.pnl_of_sql"; "Nl_rt.Decimal.ticks_to_sql"; "Nl_rt.Decimal.ticks_of_sql"; "Nl_rt.Decimal.micros_to_sql";
         "Nl_rt.Decimal.micros_of_sql"; "Nl_rt.Decimal.bp_to_sql"; "Nl_rt.Decimal.bp_of_sql"; "Nl_rt.Time.instant_to_sql";
         "Nl_rt.Time.instant_of_sql"; "Nl_rt.Time.date_to_sql"; "Nl_rt.Time.date_of_sql"; "Nl_rt.Time.weekday_to_sql";
         "Nl_rt.Time.weekday_of_sql" ]
  || match submodule sym with
     | Some ("Sql" | "Guard" | "Lazy_cell" | "Ui_fake_dom" | "Ui_test_env" | "Ui_test") -> true
     | Some _ | None -> false

(* the table's symbols that are not [ocaml_only], in table order, unique *)
let melange_syms =
  List.rev
    (List.fold_left
       (fun acc (e : entry) -> if ocaml_only e.sym || List.mem e.sym acc then acc else e.sym :: acc)
       [] table)

(* an entry's text under --target melange: its [mel] variant when it has one *)
let mel_text_of e = match e.mel with Some m -> m | None -> e.text

(* [module Nl_rt = struct <this> end] is [module_text melange_syms], each entry as [mel_text_of] gives it *)
let melange_text () = body_in (List.map (fun e -> { e with text = mel_text_of e }) table) melange_syms ^ "\n"
