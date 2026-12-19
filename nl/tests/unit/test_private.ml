(* [private] on transparent sig and .nli types (02 §3.1, 11 §5, §6). The .mli prints
   [type t = private ...]; outside the defining module a private type is matched and read, never
   constructed or updated (type/private-ctor). *)
open Nl.Ast

let prog s = Nl.Core_parse.program (Nl.Reader.read_string ~file:"t" s).tops
let show = String.concat ","
let emit s = match Nl.Emit_file.file (Testlib.tast_file ~name:"t" s) with Ok o -> o | Error ds -> failwith (Nl.Diag.code (List.hd ds))
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let private_msg = "`private` needs a variant or record definition: (type tyhead tydef private)"
let ctor_msg c m = Printf.sprintf "`%s` is private to module `%s`; call one of its constructor functions" c m

let file_sig =
  "(sig T (type zoom (| (Zoom int)) private) (type tile (record (z : zoom) (x : int) (y : int)) private) (val mk : (-> unit zoom)))\n"
  ^ "(type zoom (| (Zoom int)))\n(type tile (record (z : zoom) (x : int) (y : int)))\n"

(* the diagnostics of [src] checked as [t.nl] in a fresh directory holding [m.nli] *)
let with_nli nli src =
  let d = Testlib.temp_dir "nl-private" "" in
  Out_channel.with_open_bin (Filename.concat d "m.nli") (fun oc -> output_string oc nli);
  Nl.Diag.sort (snd (Testlib.run ~file:(Filename.concat d "t.nl") src))

let init () =
  Run.register "private: sig parses" (fun () ->
    match fst (prog "(sig M (type zoom (| (Zoom int)) private) (type tile (record (z : zoom) (x : int)) private sendable))") with
    | [ { t = Sig { items = [ SType (_, [], Some (Variant _), a); SType (_, [], Some (Record _), b) ]; _ }; _ } ] ->
        Run.eq (a.tprivate, a.tsendable) (true, false);
        Run.eq (b.tprivate, b.tsendable) (true, true)
    | _ -> failwith "shape");

  Run.register "private: needs a variant or record" (fun () ->
    List.iter
      (fun src ->
        match snd (prog src) with
        | [ d ] ->
            Run.eq ~show:Fun.id d.code "parse/bad-form";
            Run.eq ~show:Fun.id d.message private_msg
        | ds -> failwith (Printf.sprintf "%s: %d diagnostics" src (List.length ds)))
      [ "(sig M (type t private))"; "(sig M (type t int private))"; "(sig M (type t (gadt (A () t)) private))" ];
    (* the .nli form: the same rule *)
    List.iter
      (fun src ->
        match Nl.Nli.parse ~file:"m.nli" src with
        | Error [ d ] ->
            Run.eq ~show:Fun.id d.code "parse/bad-form";
            Run.eq ~show:Fun.id d.message private_msg
        | _ -> failwith (src ^ ": expected one diagnostic"))
      [ "(type t opaque private)"; "(type t int private)" ]);

  Run.register "private: .mli text" (fun () ->
    let o = emit (file_sig ^ "(fn mk ((u : unit)) : zoom (Zoom 3))\n") in
    let mli = Option.get o.mli in
    contains mli "type zoom = private Zoom of int";
    contains mli "type tile = private { z : zoom; x : int; y : int }";
    contains o.ml "type zoom = Zoom of int";
    if has o.ml "private" then failwith ("private in the .ml:\n" ^ o.ml));

  Run.register "private: the defining file constructs freely" (fun () ->
    Run.eq ~show (Testlib.codes (file_sig ^ "(fn mk ((u : unit)) : zoom (Zoom 3))\n(fn t0 () : tile {z (Zoom 1) x 2 y 3})\n(fn t1 ((t : tile)) : tile {t with x 4})\n")) []);

  Run.register "private: .nli construction refused, match allowed" (fun () ->
    let nli = "(type zoom (| (Zoom int)) private)\n(type tile (record (x : int)) private)\n" in
    let imp = "(import M (ocaml \"m.nli\"))\n" in
    (match with_nli nli (imp ^ "(fn f () : M.zoom (M.Zoom 3))\n") with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "type/private-ctor";
        Run.eq ~show:Fun.id d.message (ctor_msg "Zoom" "M")
    | ds -> failwith (show (List.map Nl.Diag.code ds)));
    let opened = imp ^ "(open M)\n" in
    (match with_nli nli (opened ^ "(fn g () : M.tile {x 1})\n") with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "type/private-ctor";
        Run.eq ~show:Fun.id d.message (ctor_msg "tile" "M")
    | ds -> failwith (show (List.map Nl.Diag.code ds)));
    (match with_nli nli (opened ^ "(fn h ((t : M.tile)) : M.tile {t with x 2})\n") with
    | [ d ] -> Run.eq ~show:Fun.id d.code "type/private-ctor"
    | ds -> failwith (show (List.map Nl.Diag.code ds)));
    Run.eq ~show
      (List.map Nl.Diag.code
         (with_nli nli (opened ^ "(fn u ((z : M.zoom)) : int (match z ((M.Zoom n) n)))\n(fn r ((t : M.tile)) : int (. t x))\n")))
      []);

  Run.register "private: refinement on a private payload still proved" (fun () ->
    let prog p =
      Printf.sprintf "(sig T (type zoom (| (Zoom {z : int | (<= 2 z)}))%s) (val bad : (-> unit zoom)))\n(type zoom (| (Zoom {z : int | (<= 2 z)})))\n(fn bad ((u : unit)) : zoom (Zoom 1))\n" p
    in
    let a = Testlib.refine_codes (prog " private") and b = Testlib.refine_codes (prog "") in
    if b = [] then failwith "the unrefined program proves";
    Run.eq ~show a b);

  Run.register "private: inner module private refused outside it" (fun () ->
    let m = "(module A (sig (type t (| (T int)) private) (val mk : (-> int t))) (type t (| (T int))) (fn mk ((n : int)) : t (T n)))\n" in
    (match Testlib.diags (m ^ "(val v : A.t (A.T 1))\n") with
    | [ d ] ->
        Run.eq ~show:Fun.id d.code "type/private-ctor";
        Run.eq ~show:Fun.id d.message (ctor_msg "T" "A")
    | ds -> failwith (show (List.map Nl.Diag.code ds)));
    Run.eq ~show (Testlib.codes (m ^ "(val w : A.t (A.mk 1))\n")) [])

(* functor parameters, inner-module records and (open A), dotted .nli items *)
let only code ds = match ds with [ (d : Nl.Diag.t) ] when d.code = code -> d | ds -> failwith (show (List.map Nl.Diag.code ds))

let init_functor_private () =
  Run.register "private: functor parameter private refused in the body" (fun () ->
    let f body =
      "(functor F ((X : (sig (type t (| (T int)) private) (type r (record (x : int)) private)))) (sig (val g : (-> X.t int))) "
      ^ "(fn g ((v : X.t)) : int (match v ((X.T n) n)))" ^ body ^ ")\n"
    in
    let d = only "type/private-ctor" (Testlib.diags (f " (fn mk ((n : int)) : X.t (X.T n))")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "T" "X");
    let d = only "type/private-ctor" (Testlib.diags (f " (open X) (fn up ((v : X.r)) : X.r {v with x 2})")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "r" "X");
    Run.eq ~show (Testlib.codes (f " (open X) (fn rd ((v : X.r)) : int (. v x))")) [];
    (* the actual argument stays unmarked: applying F to a module with private types is clean *)
    Run.eq ~show
      (Testlib.codes
         (f "" ^ "(module A (sig (type t (| (T int)) private) (type r (record (x : int)) private)) (type t (| (T int))) (type r (record (x : int))))\n(module N (F A))\n"))
      []);

  Run.register "private: inner module records and open" (fun () ->
    let m =
      "(module A (sig (type t (| (T int)) private) (type r (record (x : int)) private) (val mk : (-> int r)) (val bump : (-> r r))) "
      ^ "(type t (| (T int))) (type r (record (x : int))) (fn mk ((n : int)) : r {x n}) (fn bump ((v : r)) : r {v with x 1}))\n"
    in
    Run.eq ~show (Testlib.codes m) [];
    let d = only "type/private-ctor" (Testlib.diags (m ^ "(open A)\n(val v : A.r {x 1})\n")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "r" "A");
    let d = only "type/private-ctor" (Testlib.diags (m ^ "(open A)\n(fn up ((v : A.r)) : A.r {v with x 2})\n")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "r" "A");
    let d = only "type/private-ctor" (Testlib.diags (m ^ "(open A)\n(val w : A.t (T 1))\n")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "T" "A");
    Run.eq ~show (Testlib.codes (m ^ "(open A)\n(fn rd ((v : A.r)) : int (. v x))\n(fn u ((z : A.t)) : int (match z ((T n) n)))\n")) []);

  Run.register "private: dotted .nli item names its nested module" (fun () ->
    let nli = "(type Sub.t (| (S int)) private)\n" in
    let d = only "type/private-ctor" (with_nli nli "(import M (ocaml \"m.nli\"))\n(fn f () : M.Sub.t (M.Sub.S 1))\n") in
    Run.eq ~show:Fun.id d.message (ctor_msg "S" "M.Sub"))

(* field assignment is an update (a); a private argument does not match a
   functor parameter sig that defines the type non-private (b) *)
let init_private_args () =
  Run.register "private: set! on a private record's field refused outside" (fun () ->
    let m =
      "(module M (sig (type t (record (mutable x : int)) private) (val mk : (-> int t)) (val bump : (-> t unit))) "
      ^ "(type t (record (mutable x : int))) (fn mk ((n : int)) : t {x n}) (fn bump ((r : t)) : unit (set! (. r x) 1)))\n(open M)\n"
    in
    Run.eq ~show (Testlib.codes m) [];
    let d = only "type/private-ctor" (Testlib.diags (m ^ "(fn poke ((r : M.t)) : unit (set! (. r x) 5))\n")) in
    Run.eq ~show:Fun.id d.message (ctor_msg "t" "M");
    Run.eq ~show (Testlib.codes (m ^ "(fn rd ((r : M.t)) : int (. r x))\n")) []);

  Run.register "private: private argument refused for a non-private parameter type" (fun () ->
    let a = "(module A (sig (type t (| (T int)) private) (val mk : (-> int t))) (type t (| (T int))) (fn mk ((n : int)) : t (T n)))\n" in
    let f k = Printf.sprintf "(functor F ((X : (sig (type t%s) (val mk : (-> int t))))) (sig (val g : (-> int X.t))) (fn g ((n : int)) : X.t (X.mk n)))\n" k in
    let fx = "(functor F ((X : (sig (type t (| (T int)))))) (sig (val g : (-> int X.t))) (fn g ((n : int)) : X.t (X.T n)))\n" in
    let d = only "type/mismatch" (Testlib.diags (a ^ fx ^ "(module N (F A))\n")) in
    Run.eq ~show:Fun.id d.message "type t is private here, but its signature defines it without private";
    let r = "(module B (sig (type r (record (x : int)) private)) (type r (record (x : int))))\n" in
    let fr = "(functor G ((Y : (sig (type r (record (x : int)))))) (sig (val h : (-> int Y.r))) (open Y) (fn h ((n : int)) : Y.r {x n}))\n" in
    let d = only "type/mismatch" (Testlib.diags (r ^ fr ^ "(module P (G B))\n")) in
    Run.eq ~show:Fun.id d.message "type r is private here, but its signature defines it without private";
    (* a private or abstract parameter type accepts it; a non-private argument matches a non-private parameter *)
    List.iter (fun k -> Run.eq ~show (Testlib.codes (a ^ f k ^ "(module N (F A))\n")) []) [ ""; " (| (T int)) private" ];
    Run.eq ~show (Testlib.codes (a ^ fx ^ "(module C (type t (| (T int))))\n(module N (F C))\n")) [])
