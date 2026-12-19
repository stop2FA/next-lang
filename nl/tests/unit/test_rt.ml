let init () =
  Run.register "rt: div_opt, Arr, Int.of_float" (fun () ->
    Run.eq (Nl_rt.div_opt 7 0) None; Run.eq (Nl_rt.div_opt 7 2) (Some 3);
    Run.eq (Nl_rt.Arr.get_opt [|1;2|] 2) None; Run.eq (Nl_rt.Arr.set_opt [|1|] 0 9) true;
    Run.eq (Nl_rt.Int.of_float Float.nan) None; Run.eq (Nl_rt.Int.of_float 1e30) None; Run.eq (Nl_rt.Int.of_float 2.9) (Some 2);
    Run.eq (Nl_rt.String.sub_opt "abc" 1 5) None; Run.eq (Nl_rt.List.last_opt [1;2;3]) (Some 3);
    Run.eq (Nl_rt.Iarray.to_list (Nl_rt.Iarray.init 3 (fun i -> i))) [0;1;2]);
  (* Int.of_float at the int boundaries; div/rem truncate toward zero *)
  Run.register "rt: Int.of_float boundaries, negative div and rem" (fun () ->
    let top = Float.of_int max_int (* 2^62: one past max_int *) in
    Run.eq (Nl_rt.Int.of_float top) None;
    Run.eq (Nl_rt.Int.of_float (Float.pred top)) (Some (Float.to_int (Float.pred top)));
    Run.eq (Nl_rt.Int.of_float (Float.of_int min_int)) (Some min_int);
    Run.eq (Nl_rt.Int.of_float (Float.pred (Float.of_int min_int))) None;
    Run.eq (Nl_rt.Int.of_float Float.infinity) None; Run.eq (Nl_rt.Int.of_float Float.neg_infinity) None;
    Run.eq (Nl_rt.Int.of_float (-2.9)) (Some (-2));
    Run.eq (Nl_rt.div (-7) 2) (-3); Run.eq (Nl_rt.rem (-7) 2) (-1);
    Run.eq (Nl_rt.div 7 (-2)) (-3); Run.eq (Nl_rt.rem 7 (-2)) 1;
    Run.eq (Nl_rt.div (-7) (-2)) 3; Run.eq (Nl_rt.rem (-7) (-2)) (-1));
  Run.register "rt: nth_opt, Option.value, Char.to_string, starts_with" (fun () ->
    Run.eq (Nl_rt.List.nth_opt [1;2;3] (-1)) None; Run.eq (Nl_rt.List.nth_opt [1;2;3] 1) (Some 2);
    Run.eq (Nl_rt.Option.value None 3) 3; Run.eq (Nl_rt.Option.value (Some 4) 3) 4;
    Run.eq (Nl_rt.Char.to_string 'x') "x";
    Run.eq (Nl_rt.String.starts_with "abc" "ab") true; Run.eq (Nl_rt.String.ends_with "abc" "ab") false);
  (* the three substring operations, every pinned case *)
  Run.register "rt: String.find_opt, replace_all, split_on" (fun () ->
    let module S = Nl_rt.String in
    let show_opt = function None -> "None" | Some i -> "Some " ^ string_of_int i in
    let show_list l = "[" ^ Stdlib.String.concat "; " (Stdlib.List.map (Printf.sprintf "%S") l) ^ "]" in
    Run.eq ~show:show_opt (S.find_opt "hello" "ll") (Some 2);
    Run.eq ~show:show_opt (S.find_opt "abc" "") (Some 0);
    Run.eq ~show:show_opt (S.find_opt "" "") (Some 0);
    Run.eq ~show:show_opt (S.find_opt "" "a") None;
    Run.eq ~show:show_opt (S.find_opt "ab" "abc") None;
    Run.eq ~show:show_opt (S.find_opt "abc" "bc") (Some 1);
    Run.eq ~show:show_opt (S.find_opt "abc" "c") (Some 2);
    Run.eq ~show:show_opt (S.find_opt "abc" "x") None;
    Run.eq ~show:show_opt (S.find_opt "aab" "ab") (Some 1);
    Run.eq ~show:show_opt (S.find_opt "abab" "ab") (Some 0);
    Run.eq ~show:Fun.id (S.replace_all "a.b.c" "." "-") "a-b-c";
    Run.eq ~show:Fun.id (S.replace_all "abc" "" "x") "abc";
    Run.eq ~show:Fun.id (S.replace_all "" "" "x") "";
    Run.eq ~show:Fun.id (S.replace_all "aaa" "aa" "b") "ba";
    Run.eq ~show:Fun.id (S.replace_all "aa" "a" "aa") "aaaa";
    Run.eq ~show:Fun.id (S.replace_all "ab" "abc" "x") "ab";
    Run.eq ~show:Fun.id (S.replace_all "xab" "ab" "") "x";
    Run.eq ~show:Fun.id (S.replace_all "abab" "ab" "c") "cc";
    Run.eq ~show:show_list (S.split_on "," "a,,b") [ "a"; ""; "b" ];
    Run.eq ~show:show_list (S.split_on "," "") [ "" ];
    Run.eq ~show:show_list (S.split_on "" "abc") [ "abc" ];
    Run.eq ~show:show_list (S.split_on "" "") [ "" ];
    Run.eq ~show:show_list (S.split_on "::" "a::b") [ "a"; "b" ];
    Run.eq ~show:show_list (S.split_on "," ",a,") [ ""; "a"; "" ];
    Run.eq ~show:show_list (S.split_on "abc" "ab") [ "ab" ];
    Run.eq ~show:show_list (S.split_on "aa" "aaa") [ ""; "a" ])

let init () =
  init ();
  Run.register "rt: Test registry keeps registration order and runs nothing" (fun () ->
    let ran = ref false in
    Nl_rt.Test.add_unit "a" (fun () -> ran := true; true);
    Nl_rt.Test.add_unit "b" (fun () -> false);
    Run.eq (Stdlib.List.map fst (Nl_rt.Test.units ())) [ "a"; "b" ];
    Run.eq !ran false)

let init () =
  init ();
  let open Nl_rt in
  Run.register "rt: Pp exact strings" (fun () ->
    Run.eq (Pp.to_string Pp.int (-1)) "-1";
    Run.eq (Pp.to_string Pp.float 3.0) "3.";
    Run.eq (Pp.to_string (Pp.list Pp.int) [1;2]) "[1; 2]";
    Run.eq (Pp.to_string (Pp.list Pp.int) []) "[]";
    Run.eq (Pp.to_string (Pp.option Pp.int) (Some (-1))) "(Some (-1))";
    Run.eq (Pp.to_string (fun f () -> Pp.record f ["x", (fun f -> Pp.int f 1); "y", (fun f -> Pp.int f (-2))]) ()) "{ x = 1; y = -2 }";
    Run.eq (Pp.to_string (fun f () -> Pp.ctor f "Rect" [(fun f -> Pp.float f 1.); (fun f -> Pp.float f 2.)]) ()) "(Rect (1., 2.))";
    Run.eq (Pp.to_string (fun f () -> Pp.ctor f "Empty" []) ()) "Empty";
    Run.eq (Pp.to_string (fun f () -> Pp.tuple f [(fun f -> Pp.int f 1); (fun f -> Pp.string f "a")]) ()) "(1, \"a\")");
  (* Float.round / to_string avoid Stdlib.Float's unpolyfilled primitives and agree with it *)
  Run.register "rt: Float.round and to_string agree with Stdlib" (fun () ->
    let bits = Stdlib.Int64.bits_of_float in
    Stdlib.List.iter
      (fun x ->
        Run.eq ~show:Int64.to_string (bits (Nl_rt.Float.round x)) (bits (Stdlib.Float.round x));
        Run.eq ~show:Fun.id (Nl_rt.Float.to_string x) (Stdlib.string_of_float x))
      [ 0.; -0.; 0.5; -0.5; -0.3; 1.5; 2.5; -2.5; 0.49999999999999994; 4503599627370495.5; 4503599627370497.; 1e300; infinity; neg_infinity ];
    Run.eq (Stdlib.Float.is_nan (Nl_rt.Float.round Stdlib.nan)) true;
    Run.eq ~show:Fun.id (Nl_rt.Float.to_string (-0.)) "-0.";
    Run.eq ~show:Fun.id (Nl_rt.Pp.to_string Nl_rt.Pp.float (-0.)) "-0.";
    Run.eq ~show:Fun.id (Nl_rt.Pp.to_string Nl_rt.Pp.float 0.1) "0.1";
    Run.eq ~show:Fun.id (Nl_rt.Pp.to_string Nl_rt.Pp.float 0.) "0.");
  (* Float.of_string_opt is Stdlib.float_of_string_opt natively, on the test vector, the
     edges of OCaml's own hex reader (blanks before a hex exponent) and a deterministic sweep *)
  Run.register "rt: Float.of_string_opt agrees with Stdlib" (fun () ->
    let show = function None -> "None" | Some x -> Printf.sprintf "Some %h" x in
    let same a b =
      match (a, b) with
      | None, None -> true
      | Some x, Some y -> (Stdlib.Float.is_nan x && Stdlib.Float.is_nan y) || Stdlib.Int64.equal (Stdlib.Int64.bits_of_float x) (Stdlib.Int64.bits_of_float y)
      | _ -> false
    in
    let one s =
      let got = Nl_rt.Float.of_string_opt s and want = Stdlib.float_of_string_opt s in
      if not (same got want) then failwith (Printf.sprintf "%S: got %s, Stdlib %s" s (show got) (show want))
    in
    Stdlib.List.iter one
      [ "1.5"; "1.5 "; " 1.5"; "0b101"; "0o17"; "0x1p3"; "0x1.8p1"; "1_000.5"; "1e3"; "1e"; ".5"; "5."; ""; "+"; "-";
        "nan"; "-inf"; "Infinity"; "1.5e+3"; "0x"; "1__0"; "_1";
        "\t1.5"; "1\n"; "0B101"; "0O17"; "0x.8"; "0x1."; "0X.8P1"; "0x.p1"; "."; "e3"; "+.5"; "-nan"; "NaN"; "INF";
        "infinit"; "nan(123)"; "nan()"; "nan(a b)"; "0x1p"; "0x1p 3"; "0x1p +3"; "0x1p+ 3"; " 0x1p 3"; "-0x1p\t-3";
        "0_x1"; "0x1_p3"; "in_f"; "_-1"; "1e400"; "1e-400"; "0x1p99999999999999999999"; "4.9e-324"; "0x1e3"; "1,5" ];
    (* every string of up to 4 characters over a small alphabet *)
    let alpha = "0x.p1e+_ n" in
    let rec all k prefix = one prefix; if k > 0 then Stdlib.String.iter (fun c -> all (k - 1) (prefix ^ Stdlib.String.make 1 c)) alpha in
    all 4 "");
  Run.register "rt: Hash is 63-bit natively: a state past 2^31 survives a fold, and no fold is negative" (fun () ->
    Run.eq (Hash.fold_int (1 lsl 40) 0 > 1 lsl 31) true;
    Run.eq (Hash.fold_int max_int 7 >= 0) true;
    Run.eq (Hash.fold_string (Hash.fold_int max_int 1) "x" >= 0) true);
  Run.register "rt: Hash fold is deterministic and order-sensitive" (fun () ->
    Run.eq (Hash.fold_int (Hash.fold_int Hash.init 1) 2 <> Hash.fold_int (Hash.fold_int Hash.init 2) 1) true;
    Run.eq (Hash.fold_int (Hash.fold_int Hash.init 1) 2) (Hash.fold_int (Hash.fold_int Hash.init 1) 2));
  Run.register "rt: Json view/make round trip" (fun () ->
    Run.eq (Json.view (Json.make (Json.Assoc ["x", Json.make (Json.Int 1)]))) (Json.Assoc ["x", `Int 1]);
    Run.eq (match Json.from_string "{" with Error _ -> true | Ok _ -> false) true;
    Run.eq (Json.to_string (Json.make (Json.List [Json.make Json.Null]))) "[null]");
  Run.register "rt: Json field_opt/string_opt/items_opt go through view" (fun () ->
    let p s = match Json.from_string s with Ok j -> j | Error e -> failwith e in
    Run.eq (Json.field_opt "a" (p {|{"a":1,"a":2}|})) (Some (`Int 1));
    Run.eq (Json.field_opt "a" (p {|{"a":null}|})) (Some `Null);
    Run.eq (Json.field_opt "b" (p {|{"a":null}|})) None;
    Run.eq (Json.field_opt "a" (p "[1]")) None;
    Run.eq (Json.string_opt (p {|"x"|})) (Some "x");
    Run.eq (Json.string_opt (p "1")) None;
    Run.eq (Json.string_opt (p "123456789012345678901234567890")) (Some "123456789012345678901234567890");
    Run.eq (Json.items_opt (p "[1,2]")) (Some [ `Int 1; `Int 2 ]);
    Run.eq (Json.items_opt (p "{}")) None;
    Run.eq (Json.items_opt (`Tuple [ `Int 1 ])) (Some [ `Int 1 ]));
  Run.register "rt: Sexp_of strings" (fun () ->
    Run.eq (Sexp_of.to_string (Sexp_of.list Sexp_of.int [1;2])) "(1 2)";
    Run.eq (Sexp_of.to_string (Sexp_of.option Sexp_of.int None)) "()";
    Run.eq (Sexp_of.to_string (Sexp_of.opaque "t" 5)) "<opaque:t>")
  ;
  let open Nl_rt in
  Run.register "rt: Test.run reports pass, fail, exception, timeout in order" (fun () ->
    Test.reset ();
    Test.add_unit "ok" (fun () -> true);
    Test.add_unit "bad" (fun () -> false);
    Test.add_unit "raises" (fun () -> failwith "boom");
    Test.add_unit "hang" (fun () -> let rec f () = f () in f ());
    let t0 = Unix.gettimeofday () in
    let rs = Test.run ~timeout:0.5 () in
    Run.eq (Unix.gettimeofday () -. t0 < 2.0) true;
    Run.eq (Stdlib.List.map (fun (r : Test.result) -> r.status) rs)
      [ Test.Pass; Test.Fail { counterexample = None; diagnostic = None };
        Test.Fail { counterexample = None; diagnostic = Some "exception: Failure(\"boom\")" };
        Test.Timeout ];
    Test.reset ());
  Run.register "rt: Test.run property counterexample is minimal and seeded" (fun () ->
    Test.reset ();
    Test.add_property "small" QCheck2.Gen.int Sexp_of.int (fun x -> x < 100);
    let r1 = Test.run ~seed:42 () in
    Run.eq (Stdlib.List.map (fun (r : Test.result) -> (r.status, r.seed)) r1)
      [ (Test.Fail { counterexample = Some "100"; diagnostic = None }, Some 42) ];
    Run.eq (Test.run ~seed:42 ()) r1;
    Test.reset ());
  Run.register "rt: Test.run filter" (fun () ->
    Test.reset ();
    Test.add_unit "ok" (fun () -> true);
    Test.add_unit "bad" (fun () -> false);
    Run.eq (Stdlib.List.map (fun (r : Test.result) -> r.name) (Test.run ~filter:"ok" ())) [ "ok" ];
    Test.reset ())

let () =
  Run.register "rt: Seq.take clamps negatives; Gen shims accept valid input" (fun () ->
    Run.eq (List.of_seq (Nl_rt.Seq.take (-1) (List.to_seq [ 1; 2 ]))) [];
    Run.eq (List.of_seq (Nl_rt.Seq.take 1 (List.to_seq [ 1; 2 ]))) [ 1 ];
    let v = QCheck2.Gen.generate1 (Nl_rt.Gen.int_range 3 3) in
    Run.eq v 3;
    Run.eq (QCheck2.Gen.generate1 (Nl_rt.Gen.oneof [ QCheck2.Gen.return 7 ])) 7;
    Run.eq (QCheck2.Gen.generate1 (Nl_rt.Gen.oneof_list [ 9 ])) 9)

let () =
  Run.register "rt: default Gen.list and Gen.string are size-bounded (small_nat: at most 99)" (fun () ->
    let rand = Random.State.make [| 1 |] in
    let g = Nl_rt.Gen.list Nl_rt.Gen.string in
    for _ = 1 to 100 do
      let l = QCheck2.Gen.generate1 ~rand g in
      if List.length l > 99 then failwith "list too long";
      List.iter (fun s -> if String.length s > 99 then failwith "string too long") l
    done)

(* an abort inside a test child is a Fail carrying the abort message (and, in a
   property, the counterexample), not "exited with code 2" *)
let () =
  let open Nl_rt in
  Run.register "rt: aborts in a test child surface their message" (fun () ->
    Test.reset ();
    Test.add_unit "todo" (fun () -> Nl_rt.todo "t.nl:3 later");
    Test.add_unit "check" (fun () -> Nl_rt.check "pos: requires" false; true);
    Test.add_property "contract" QCheck2.Gen.nat_small Sexp_of.int (fun x -> Nl_rt.check "pos: requires" (x < 5); true);
    Test.add_property "such-that" (Nl_rt.Gen.such_that (fun x -> x > 1000) QCheck2.Gen.int) Sexp_of.int (fun x -> x < 2000);
    Test.add_property "such-that exhausted" (Nl_rt.Gen.such_that (fun _ -> false) QCheck2.Gen.int) Sexp_of.int (fun _ -> true);
    let rs = Test.run ~seed:1 ~timeout:5.0 () in
    let show = function
      | Test.Pass -> "pass"
      | Test.Timeout -> "timeout"
      | Test.Fail { counterexample; diagnostic } ->
          Printf.sprintf "fail %s %s" (Stdlib.Option.value counterexample ~default:"-") (Stdlib.Option.value diagnostic ~default:"-")
    in
    Run.eq ~show:(Stdlib.String.concat " | ") (Stdlib.List.map (fun (r : Test.result) -> show r.status) rs)
      [ "fail - nl: todo at t.nl:3 later"; "fail - nl: runtime check failed: pos: requires";
        "fail 5 nl: runtime check failed: pos: requires"; "fail 2000 -";
        "fail - nl: runtime check failed: Gen.such-that: predicate rejected 100 values in a row" ];
    Test.reset ())

(* Nl_rt.Bounded. The property compares the cache with a naive model,
   an association list in recency order (oldest first) with the same rules: an entry expires when
   now >= stored + ttl_ms; find? of an expired entry removes it; a hit moves it to the back under Lru only;
   add of a value heavier than max_weight changes nothing (Too_heavy); otherwise add drops the expired
   entries at the head, replaces the key (Lru: moves it to the back; Fifo: keeps its place) or appends it,
   then evicts from the head until both bounds hold, never evicting the entry it just stored (one at the
   head under Fifo moves to the back) *)
module Bounded_model = struct
  type op = Add of string * string | Find of string | Remove of string | Sweep | Tick of int

  type case = { cap : int; max_weight : int; ttl : int option; ops : op list }

  let show_op = function
    | Add (k, v) -> Printf.sprintf "add %s %S" k v
    | Find k -> "find " ^ k
    | Remove k -> "remove " ^ k
    | Sweep -> "sweep"
    | Tick d -> Printf.sprintf "tick %d" d

  let show c =
    Printf.sprintf "cap %d max_weight %d ttl %s: %s" c.cap c.max_weight
      (match c.ttl with None -> "none" | Some t -> string_of_int t)
      (String.concat "; " (List.map show_op c.ops))

  let gen =
    let open QCheck2.Gen in
    let key = map (fun i -> String.make 1 (Char.chr (97 + i))) (int_range 0 11) in
    let value = string_size ~gen:(char_range 'a' 'z') (int_range 0 20) in
    let op =
      oneof_weighted
        [ (4, map2 (fun k v -> Add (k, v)) key value); (3, map (fun k -> Find k) key); (1, map (fun k -> Remove k) key);
          (1, pure Sweep); (2, map (fun d -> Tick d) (int_range 0 20)) ]
    in
    let* cap = int_range 1 8 in
    let* max_weight = int_range cap 64 in
    let* ttl = option (int_range 1 50) in
    let+ ops = list_size (int_range 0 60) op in
    { cap; max_weight; ttl; ops }

  let expired ttl now stored = match ttl with None -> false | Some t -> now >= stored +. float_of_int t
  let weight l = List.fold_left (fun a (_, v, _) -> a + String.length v) 0 l
  let without k l = List.filter (fun (k', _, _) -> k' <> k) l

  let find policy ttl now k l =
    match List.find_opt (fun (k', _, _) -> k' = k) l with
    | None -> (None, l)
    | Some (_, _, st) when expired ttl now st -> (None, without k l)
    | Some ((_, v, _) as e) -> (Some v, if policy = Nl_rt.Bounded.Lru then without k l @ [ e ] else l)

  let add policy ttl ~cap ~max_weight now k v l =
    if String.length v > max_weight then (Nl_rt.Bounded.Too_heavy, l)
    else
      let rec drop = function (_, _, st) :: r when expired ttl now st -> drop r | l -> l in
      let l = drop l in
      let l =
        if List.exists (fun (k', _, _) -> k' = k) l && policy = Nl_rt.Bounded.Fifo then
          List.map (fun ((k', _, _) as e) -> if k' = k then (k, v, now) else e) l
        else without k l @ [ (k, v, now) ]
      in
      let rec evict l =
        if List.length l > cap || weight l > max_weight then
          match l with ((k', _, _) as e) :: r -> if k' = k then evict (r @ [ e ]) else evict r | [] -> []
        else l
      in
      (Nl_rt.Bounded.Stored, evict l)

  (* runs [c] on a fresh cache and the model side by side; None, or the first disagreement *)
  let run policy c =
    let module C = Nl_rt.Bounded.Cache in
    let cache = C.make ~cap:c.cap ~policy ~weight:String.length ~max_weight:c.max_weight ?ttl_ms:c.ttl () in
    let now = ref 0. and model = ref [] in
    let fail i what = Some (Printf.sprintf "op %d (%s): %s" i (show_op (List.nth c.ops i)) what) in
    let rec go i = function
      | [] -> None
      | op :: rest -> (
          let step =
            match op with
            | Add (k, v) ->
                let before = (C.length cache, C.weight cache) in
                let r = C.add cache ~now:!now k v in
                let r', m = add policy c.ttl ~cap:c.cap ~max_weight:c.max_weight !now k v !model in
                model := m;
                if r <> r' then fail i "add result differs from the model"
                else if r = Nl_rt.Bounded.Too_heavy && (C.length cache, C.weight cache) <> before then fail i "Too_heavy changed the cache"
                else if r = Nl_rt.Bounded.Stored && not (List.exists (fun (k', v', _) -> k' = k && v' = v) m) then fail i "model lost the stored entry"
                (* a find? right after Stored moves nothing: under Lru the key is already the most recent *)
                else if r = Nl_rt.Bounded.Stored && C.find_opt cache ~now:!now k <> Some v then fail i "the cache lost the entry it just stored"
                else None
            | Find k ->
                let got = C.find_opt cache ~now:!now k in
                let want, m = find policy c.ttl !now k !model in
                let stale = match List.find_opt (fun (k', _, _) -> k' = k) !model with Some (_, _, st) -> expired c.ttl !now st | None -> false in
                model := m;
                if got <> want then fail i (Printf.sprintf "find? %s, model %s" (Option.value got ~default:"None") (Option.value want ~default:"None"))
                else if stale && got <> None then fail i "find? returned an expired value"
                else None
            | Remove k -> C.remove cache k; model := without k !model; None
            | Sweep -> C.sweep cache ~now:!now; model := List.filter (fun (_, _, st) -> not (expired c.ttl !now st)) !model; None
            | Tick d -> now := !now +. float_of_int d; None
          in
          match step with
          | Some _ as f -> f
          | None ->
              let len = C.length cache and w = C.weight cache in
              if len > c.cap then fail i "length > cap"
              else if w > c.max_weight then fail i "weight > max_weight"
              else if len <> List.length !model then fail i (Printf.sprintf "length %d, model %d" len (List.length !model))
              else if w <> weight !model then fail i (Printf.sprintf "weight %d, model %d" w (weight !model))
              else go (i + 1) rest)
    in
    go 0 c.ops

  (* [~huge]: every case runs with [max_weight = max_int], so a sum near the top cannot overflow *)
  let property ?(huge = false) policy name =
    let failure = ref None in
    let gen = if huge then QCheck2.Gen.map (fun c -> { c with max_weight = max_int }) gen else gen in
    let t =
      QCheck2.Test.make ~count:10_000 ~name ~print:show gen (fun c ->
          match run policy c with None -> true | Some m -> failure := Some m; false)
    in
    try QCheck2.Test.check_exn ~rand:(Random.State.make [| 2 |]) t
    with e -> failwith (Printexc.to_string e ^ "\n" ^ Option.value !failure ~default:"")
end

let init () =
  init ();
  let module B = Nl_rt.Bounded in
  Run.register "rt: bounded cache invariants (lru)" (fun () -> Bounded_model.property B.Lru "bounded lru");
  Run.register "rt: bounded cache invariants (fifo)" (fun () -> Bounded_model.property B.Fifo "bounded fifo");
  Run.register "rt: bounded cache invariants (max_weight = max_int)" (fun () ->
    Bounded_model.property ~huge:true B.Lru "bounded lru huge";
    Bounded_model.property ~huge:true B.Fifo "bounded fifo huge");
  Run.register "rt: bounded cache weights near max_int do not overflow" (fun () ->
    (* a weight of max_int against the default max_weight (= cap) is always Too_heavy *)
    let c = B.Cache.make ~cap:4 ~weight:(fun _ -> max_int) () in
    Run.eq (B.Cache.add c ~now:0. "a" 1) B.Too_heavy;
    Run.eq (B.Cache.length c, B.Cache.weight c) (0, 0);
    (* two near-max_int weights under max_weight = max_int: the second evicts the first, no wrap *)
    List.iter
      (fun policy ->
        let c = B.Cache.make ~cap:4 ~policy ~weight:Fun.id ~max_weight:max_int () in
        Run.eq (B.Cache.add c ~now:0. "a" (max_int - 1)) B.Stored;
        Run.eq (B.Cache.add c ~now:0. "b" (max_int - 1)) B.Stored;
        Run.eq ~show:(fun (l, w) -> Printf.sprintf "%d,%d" l w) (B.Cache.length c, B.Cache.weight c) (1, max_int - 1);
        Run.eq (B.Cache.find_opt c ~now:0. "b") (Some (max_int - 1));
        Run.eq (B.Cache.add c ~now:0. "c" max_int) B.Stored;
        Run.eq ~show:(fun (l, w) -> Printf.sprintf "%d,%d" l w) (B.Cache.length c, B.Cache.weight c) (1, max_int);
        (* small weights next to it: the heavy entry goes, the small ones stay *)
        Run.eq (B.Cache.add c ~now:0. "d" 1) B.Stored;
        Run.eq (B.Cache.add c ~now:0. "e" 2) B.Stored;
        Run.eq ~show:(fun (l, w) -> Printf.sprintf "%d,%d" l w) (B.Cache.length c, B.Cache.weight c) (2, 3))
      [ B.Lru; B.Fifo ]);
  Run.register "rt: bounded cache lru vs fifo" (fun () ->
    let kept policy =
      let c = B.Cache.make ~cap:2 ~policy () in
      ignore (B.Cache.add c ~now:0. "a" 1);
      ignore (B.Cache.add c ~now:0. "b" 2);
      ignore (B.Cache.find_opt c ~now:0. "a");
      ignore (B.Cache.add c ~now:0. "c" 3);
      List.filter (fun k -> B.Cache.find_opt c ~now:0. k <> None) [ "a"; "b"; "c" ]
    in
    Run.eq ~show:(String.concat ",") (kept B.Lru) [ "a"; "c" ];
    Run.eq ~show:(String.concat ",") (kept B.Fifo) [ "b"; "c" ];
    (* the default policy is Lru *)
    let c = B.Cache.make ~cap:2 () in
    ignore (B.Cache.add c ~now:0. "a" 1);
    ignore (B.Cache.add c ~now:0. "b" 2);
    ignore (B.Cache.find_opt c ~now:0. "a");
    ignore (B.Cache.add c ~now:0. "c" 3);
    Run.eq (B.Cache.find_opt c ~now:0. "b") None);
  Run.register "rt: bounded cache expiry on find" (fun () ->
    let c = B.Cache.make ~cap:4 ~ttl_ms:10 () in
    Run.eq (B.Cache.add c ~now:0. "a" 1) B.Stored;
    Run.eq (B.Cache.find_opt c ~now:9.5 "a") (Some 1);
    Run.eq (B.Cache.find_opt c ~now:10. "a") None;
    Run.eq (B.Cache.length c) 0;
    (* without ttl_ms, ~now is ignored *)
    let c = B.Cache.make ~cap:4 () in
    ignore (B.Cache.add c ~now:0. "a" 1);
    Run.eq (B.Cache.find_opt c ~now:1e12 "a") (Some 1));
  Run.register "rt: bounded cache weight, too heavy, sweep, clear" (fun () ->
    let c = B.Cache.make ~cap:8 ~weight:String.length ~max_weight:10 ~ttl_ms:5 () in
    Run.eq (B.Cache.add c ~now:0. "a" "123456") B.Stored;
    Run.eq (B.Cache.add c ~now:1. "big" "12345678901") B.Too_heavy;
    Run.eq (B.Cache.length c, B.Cache.weight c) (1, 6);
    Run.eq (B.Cache.add c ~now:2. "b" "12345") B.Stored;
    (* 6 + 5 > 10: a goes *)
    Run.eq (B.Cache.find_opt c ~now:2. "a", B.Cache.weight c) (None, 5);
    Run.eq (B.Cache.add c ~now:3. "c" "1") B.Stored;
    B.Cache.sweep c ~now:7.;
    Run.eq (B.Cache.length c, B.Cache.weight c) (1, 1);
    B.Cache.remove c "c";
    Run.eq (B.Cache.length c, B.Cache.weight c) (0, 0);
    ignore (B.Cache.add c ~now:8. "d" "1");
    B.Cache.clear c;
    Run.eq (B.Cache.length c, B.Cache.weight c, B.Cache.find_opt c ~now:8. "d") (0, 0, None);
    (* a custom weight without max_weight: max_weight defaults to cap *)
    let c = B.Cache.make ~cap:3 ~weight:String.length () in
    Run.eq (B.Cache.add c ~now:0. "a" "1234") B.Too_heavy;
    Run.eq (B.Cache.add c ~now:0. "a" "123") B.Stored);
  Run.register "rt: bounded cache keeps its order over a long run of hits" (fun () ->
    (* every Lru hit re-queues its key; the stale queue entries are compacted along the way, and the recency
       order survives the compaction *)
    let c = B.Cache.make ~cap:3 () in
    List.iter (fun k -> ignore (B.Cache.add c ~now:0. k k)) [ "a"; "b"; "c" ];
    for i = 1 to 100_000 do ignore (B.Cache.find_opt c ~now:0. (if i mod 2 = 0 then "a" else "b")) done;
    ignore (B.Cache.add c ~now:0. "d" "d");
    Run.eq (List.map (fun k -> B.Cache.find_opt c ~now:0. k) [ "a"; "b"; "c"; "d" ]) [ Some "a"; Some "b"; None; Some "d" ]);
  Run.register "rt: bounded cache memory stays bounded" (fun () ->
    (* the recency queue is compacted (ghosts dropped), so the structure stays O(cap) under a long run of
       Lru hits, of add/remove churn and of Fifo re-adds: each phase stays under 1024 reachable words, while an
       uncompacted queue would grow with each of the 1,000,000 operations *)
    let words c = Obj.reachable_words (Obj.repr c) in
    let bound what c = if words c >= 1024 then failwith (Printf.sprintf "%s: %d words" what (words c)) in
    let c = B.Cache.make ~cap:2 () in
    ignore (B.Cache.add c ~now:0. 0 0);
    for _ = 1 to 1_000_000 do ignore (B.Cache.find_opt c ~now:0. 0) done;
    bound "lru hits" c;
    for i = 1 to 1_000_000 do ignore (B.Cache.add c ~now:0. i i); B.Cache.remove c i done;
    bound "add/remove churn" c;
    let c = B.Cache.make ~cap:2 ~policy:B.Fifo () in
    for i = 1 to 1_000_000 do ignore (B.Cache.add c ~now:0. (i mod 2) i) done;
    bound "fifo re-adds" c);
  Run.register "rt: bounded queue" (fun () ->
    let q = B.Queue.make ~cap:2 in
    Run.eq (B.Queue.push q 1) B.Pushed;
    Run.eq (B.Queue.push q 2) B.Pushed;
    Run.eq (B.Queue.push q 3) B.Full;
    Run.eq (B.Queue.length q) 2;
    Run.eq (B.Queue.pop_opt q) (Some 1);
    Run.eq (B.Queue.push q 3) B.Pushed;
    let a = B.Queue.pop_opt q in
    let b = B.Queue.pop_opt q in
    Run.eq (a, b, B.Queue.pop_opt q, B.Queue.length q) (Some 2, Some 3, None, 0));
  Run.register "rt: Quota make/spend/remaining/limit/reset" (fun () ->
    let module Q = Nl_rt.Quota in
    let q = Q.make ~limit:7 in
    Run.eq (Q.spend q 3) Q.Spent;
    Run.eq (Q.remaining q) 4;
    Run.eq (Q.spend q 5) Q.Exhausted;
    Run.eq (Q.remaining q) 4;
    Run.eq (Q.spend q 4) Q.Spent;
    Run.eq (Q.remaining q) 0;
    Run.eq (Q.spend q 0) Q.Spent;
    Run.eq (Q.spend q (-1)) Q.Spent;
    Run.eq (Q.remaining q) 0;
    Run.eq (Q.limit q) 7;
    Q.reset q;
    Run.eq (Q.remaining q) 7;
    Run.eq (match Q.make ~limit:0 with _ -> false | exception Invalid_argument _ -> true) true);
  Run.register "rt: Quota spend is atomic across domains" (fun () ->
    let module Q = Nl_rt.Quota in
    let q = Q.make ~limit:1000 in
    let work () = let n = ref 0 in for _ = 1 to 1000 do if Q.spend q 1 = Q.Spent then incr n done; !n in
    (* Domain.spawn forbids any later Unix.fork (the Test.run tests fork), so the two domains run in a child *)
    (match Unix.fork () with
     | 0 ->
         Unix._exit
           (try
              let d1 = Domain.spawn work and d2 = Domain.spawn work in
              let a = Domain.join d1 in
              let b = Domain.join d2 in
              if a + b = 1000 && Q.remaining q = 0 then 0 else 1
            with _ -> 3)
     | pid -> Run.eq (snd (Unix.waitpid [] pid)) (Unix.WEXITED 0));
    Testlib.forks_done := true);
  Run.register "rt: stamps" (fun () ->
    Run.eq (Nl_rt.Ui.to_stamp 1234.5) 1234.5)

let () =
  Run.register "rt: Guard levels" (fun () ->
    let g1 = Nl_rt.Guard.create ~level:1 (fun () -> 1) and g2 = Nl_rt.Guard.create ~level:2 (fun () -> 2) in
    Run.eq (Nl_rt.Guard.with_lock g1 (fun a -> Nl_rt.Guard.with_lock g2 (fun b -> a + b))) 3;
    Run.eq (Domain.DLS.get Nl_rt.Guard.held) [];
    let msg = "nl: lock order: level 1 taken inside a level 2 section (levels must strictly increase)" in
    Run.eq (try ignore (Nl_rt.Guard.with_lock g2 (fun _ -> Nl_rt.Guard.with_lock g1 (fun b -> b))); "none" with Nl_rt.Guard.Lock_order m -> m) msg;
    Run.eq (Domain.DLS.get Nl_rt.Guard.held) [];
    Run.eq (Nl_rt.Guard.with_lock g2 (fun b -> b)) 2;
    Run.eq (try ignore (Nl_rt.Guard.with_lock g2 (fun _ -> Nl_rt.Guard.with_lock g2 (fun b -> b))); "none" with Nl_rt.Guard.Lock_order _ -> "order" | Sys_error _ -> "sys") "order";
    Run.eq (try Nl_rt.Guard.with_lock g1 (fun _ -> raise Exit) with Exit -> 0) 0;
    Run.eq (Domain.DLS.get Nl_rt.Guard.held) [];
    Run.eq (Nl_rt.Guard.with_lock g1 (fun a -> a)) 1;
    let u = Nl_rt.Guard.create (fun () -> 10) in
    Run.eq (Nl_rt.Guard.with_lock g2 (fun _ -> Nl_rt.Guard.with_lock u (fun x -> x))) 10;
    Run.eq (Nl_rt.Guard.with_lock u (fun _ -> Nl_rt.Guard.with_lock g1 (fun x -> x))) 1;
    Run.eq (Nl_rt.Guard.swap_lock g1 (fun a -> (a, Nl_rt.Guard.swap_lock g2 (fun b -> (b, a + b))))) 3;
    Run.eq (try ignore (Nl_rt.Guard.swap_lock g2 (fun b -> (b, Nl_rt.Guard.swap_lock g1 (fun a -> (a, a))))); "none" with Nl_rt.Guard.Lock_order _ -> "order") "order";
    Run.eq (Domain.DLS.get Nl_rt.Guard.held) [];
    Run.eq (Nl_rt.Guard.swap_lock g2 (fun b -> (b, b))) 2;
    Run.eq (try ignore (Nl_rt.Guard.swap_lock g2 (fun b -> (b, Nl_rt.Guard.swap_lock g2 (fun c -> (c, c))))); "none" with Nl_rt.Guard.Lock_order _ -> "order" | Sys_error _ -> "sys") "order";
    (* Domain.spawn forbids any later Unix.fork (the Test.run tests fork), so the two domains run in a child *)
    (match Unix.fork () with
     | 0 ->
         let ds = List.init 2 (fun _ -> Domain.spawn (fun () -> List.init 200 (fun _ -> Nl_rt.Guard.with_lock g1 (fun a -> Nl_rt.Guard.with_lock g2 (fun b -> a + b))) |> List.fold_left ( + ) 0)) in
         Unix._exit (match List.map Domain.join ds with l -> if l = [ 600; 600 ] then 0 else 1 | exception _ -> 2)
     | pid -> Run.eq (snd (Unix.waitpid [] pid)) (Unix.WEXITED 0)))

(* Nl_rt.Wide is [int] natively; floor division as Time's *)
let init () =
  init ();
  Run.register "rt: Wide native is int" (fun () ->
    let module W = Nl_rt.Wide in
    Run.eq (W.of_string "4611686018427") 4611686018427;
    Run.eq (W.fdiv (-7) 2) (-4); Run.eq (W.fmod (-7) 2) 1;
    Run.eq (W.fdiv 7 (-2)) (-4); Run.eq (W.fmod 7 (-2)) (-1); Run.eq (W.fdiv 6 2) 3; Run.eq (W.fmod (-6) 2) 0;
    Run.eq (W.div (-7) 2) (-3); Run.eq (W.rem (-7) 2) (-1);
    Run.eq (W.to_int_opt W.max_int) (Some max_int);
    Run.eq W.us_per_second 1_000_000; Run.eq W.us_per_minute 60_000_000; Run.eq W.us_per_hour 3_600_000_000;
    Run.eq W.us_per_day 86_400_000_000;
    Run.eq (W.of_float_floor 1.9) 1; Run.eq (W.of_float_floor (-1.1)) (-2);
    Run.eq (W.to_string (W.neg 42)) "-42"; Run.eq (W.to_float 3) 3.;
    Run.eq (W.land_max_int (-1)) max_int; Run.eq (W.hash 5) (Hashtbl.hash 5);
    Run.eq (W.add W.one W.one, W.sub W.zero W.one, W.mul 6 7, W.abs (-3), W.succ 1, W.pred 1) (2, -1, 42, 3, 2, 0);
    Run.eq (W.compare 1 2, W.equal 3 3, W.min 1 2, W.max 1 2, W.min_int) (-1, true, 1, 2, min_int);
    Run.eq (W.of_int 9, W.to_int 9) (9, 9);
    Run.eq (try ignore (W.of_string "x"); "none" with Failure _ -> "failure") "failure")

(* the Stdlib-only JSON writer behind (derive to-req-json) *)
let () =
  let module W = Nl_rt.Json_write in
  Run.register "rt: Json_write string escaping (RFC 8259)" (fun () ->
    List.iter
      (fun (raw, want) -> Run.eq ~show:Fun.id (W.string raw) want)
      [ ("", {|""|}); ("abc", {|"abc"|}); ("\"", {|"\""|}); ("\\", {|"\\"|}); ("\n\r\t\b\012", {|"\n\r\t\b\f"|});
        ("\x00", {|"\u0000"|}); ("\x01\x1f", {|"\u0001\u001f"|}); ("\x7f", "\"\x7f\""); ("/", {|"/"|});
        ("caf\xc3\xa9 \xf0\x9f\x98\x80", "\"caf\xc3\xa9 \xf0\x9f\x98\x80\""); ("</script>", {|"</script>"|});
        ("a\"b\\c\nd", {|"a\"b\\c\nd"|}) ];
    (* every byte below 0x20 is escaped, every other byte but quote and backslash is as is *)
    for c = 0 to 255 do
      let s = W.string (String.make 1 (Char.chr c)) in
      let inner = String.sub s 1 (String.length s - 2) in
      if c < 0x20 && inner.[0] <> '\\' then failwith (Printf.sprintf "byte %d unescaped" c);
      if c >= 0x20 && c <> 34 && c <> 92 && inner <> String.make 1 (Char.chr c) then failwith (Printf.sprintf "byte %d changed" c)
    done;
    (* Yojson reads every escape back *)
    let all = String.init 256 Char.chr in
    match Yojson.Safe.from_string (W.string (String.sub all 0 128)) with
    | `String s -> Run.eq ~show:String.escaped s (String.sub all 0 128)
    | _ -> failwith "not a string");
  Run.register "rt: Json_write numbers, literals and float formats" (fun () ->
    Run.eq ~show:Fun.id (W.int 0) "0";
    Run.eq ~show:Fun.id (W.int (-42)) "-42";
    Run.eq ~show:Fun.id (W.int max_int) (string_of_int max_int);
    Run.eq ~show:Fun.id (W.bool true ^ W.bool false ^ W.null) "truefalsenull";
    List.iter
      (fun (x, want) -> Run.eq ~show:Fun.id (W.float x) want)
      [ (0.0, "0.0"); (-0.0, "-0.0"); (1.0, "1.0"); (-2.0, "-2.0"); (0.1, "0.1"); (1.5, "1.5"); (100.0, "100.0");
        (1e21, "1e+21"); (1e-7, "1e-07"); (123456789012345680.0, "1.2345678901234568e+17"); (1.0 /. 3.0, "0.3333333333333333");
        (5e-324, "4.94065645841247e-324"); (max_float, "1.7976931348623157e+308") ];
    (* the shortest text that reads back as the same float, on many values *)
    let rand = Random.State.make [| 7 |] in
    for _ = 1 to 2000 do
      let x = Int64.float_of_bits (Random.State.int64 rand Int64.max_int) in
      let x = if Random.State.bool rand then -.x else x in
      if Float.is_finite x then (
        let s = W.float x in
        if float_of_string s <> x then failwith ("does not read back: " ^ s);
        match Yojson.Safe.from_string s with `Float y when y = x -> () | _ -> failwith ("yojson: " ^ s))
    done;
    (* NaN and the infinities abort (as Nl_rt.div by zero); in a test child the abort is
       a failure carrying the message *)
    Nl_rt.Test.reset ();
    List.iter
      (fun (n, x) -> Nl_rt.Test.add_unit n (fun () -> ignore (W.float x); true))
      [ ("nan", nan); ("inf", infinity); ("-inf", neg_infinity); ("-nan", -.nan) ];
    let rs = Nl_rt.Test.run ~seed:1 ~timeout:5.0 () in
    let show = function
      | Nl_rt.Test.Fail { diagnostic = Some d; _ } -> "fail " ^ d
      | Nl_rt.Test.Fail _ -> "fail -"
      | Nl_rt.Test.Pass -> "pass"
      | Nl_rt.Test.Timeout -> "timeout"
    in
    Run.eq ~show:(String.concat " | ") (List.map (fun (r : Nl_rt.Test.result) -> show r.status) rs)
      (List.init 4 (fun _ -> "fail nl: to-req-json: NaN or infinity in a float"));
    Nl_rt.Test.reset ());
  Run.register "rt: Json_write arrays and objects nest in order" (fun () ->
    Run.eq ~show:Fun.id (W.array []) "[]";
    Run.eq ~show:Fun.id (W.obj []) "{}";
    Run.eq ~show:Fun.id (W.array [ W.int 1; W.string "a"; W.null ]) {|[1,"a",null]|};
    Run.eq ~show:Fun.id (W.obj [ ("b", W.int 1); ("a", W.bool true); ("b", W.null) ]) {|{"b":1,"a":true,"b":null}|};
    Run.eq ~show:Fun.id (W.obj [ ("k\"\n", W.array [ W.obj [ ("x", W.array []) ]; W.array [ W.array [] ] ]) ]) {|{"k\"\n":[{"x":[]},[[]]]}|};
    let text = W.obj [ ("a", W.array [ W.int 1; W.float 2.5; W.string "\x01" ]); ("session.user", W.string "u") ] in
    Run.eq (Yojson.Safe.from_string text) (`Assoc [ ("a", `List [ `Int 1; `Float 2.5; `String "\x01" ]); ("session.user", `String "u") ]))

(* behaviour of the pure prelude modules that their .nli files do not state, each test
   named by the sentence it pins. An abort raises through the serving hook instead of exiting the runner. *)
let abort_of = Testlib.abort_of

let () =
  Run.register "rt: Array.make, Array.init, List.init and String.make abort on a negative length" (fun () ->
    Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt.Arr.make (-1) 0)) "nl: runtime check failed: Arr.make: negative length";
    Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt.Arr.init (-1) Fun.id)) "nl: runtime check failed: Arr.init: negative length";
    Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt.List.init (-1) Fun.id)) "nl: runtime check failed: List.init: negative length";
    Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt.String.make (-1) 'a')) "nl: runtime check failed: String.make: negative length";
    (* a length the shim accepts is the result's length: the .nli refinement (= (alen r) n) holds whenever it returns *)
    Run.eq (Array.length (Nl_rt.Arr.make 0 'x'), Array.length (Nl_rt.Arr.init 3 Fun.id)) (0, 3));
  Run.register "rt: Gen.list-sized draws k <= min 4 n elements, each sized n / (k + 1)" (fun () ->
    let rand = Random.State.make [| 3 |] in
    let seen = ref [] in
    let g = Nl_rt.Gen.list_sized (fun m -> seen := m :: !seen; QCheck2.Gen.return m) in
    for n = 0 to 12 do
      for _ = 1 to 50 do
        let l = QCheck2.Gen.generate1 ~rand (g n) in
        let k = List.length l in
        if k > min 4 n then failwith (Printf.sprintf "n=%d: %d elements" n k);
        List.iter (fun m -> if m <> n / (k + 1) then failwith (Printf.sprintf "n=%d k=%d: element sized %d" n k m)) l
      done
    done;
    Run.eq (List.length (QCheck2.Gen.generate1 ~rand (g (-5)))) 0);
  Run.register "rt: Atomic.compare_and_set compares physically" (fun () ->
    let s = String.make 2 'a' in
    let a = Atomic.make s in
    Run.eq (Atomic.compare_and_set a (String.make 2 'a') "b") false;
    Run.eq (Atomic.get a == s) true;
    Run.eq (Atomic.compare_and_set a s "b") true)
