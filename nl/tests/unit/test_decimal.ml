(* Nl_rt.Decimal: strict parsers, format, floor/ceil division, exact mul_div_floor, scale products, hooks. *)
module D = Nl_rt.Decimal

let show_o = function None -> "None" | Some n -> "Some " ^ string_of_int n
let show_r = function Ok n -> "Ok " ^ string_of_int n | Error e -> "Error " ^ e
let is_err = function Error _ -> true | Ok _ -> false

let checked_mul x y =
  if x = 0 || y = 0 then Some 0
  else
    let r = x * y in
    if r / y = x && not (x = min_int && y = -1) && not (y = min_int && x = -1) then Some r else None

let init () =
  Run.register "decimal: parse accept" (fun () ->
    let e = Run.eq ~show:show_o in
    e (D.parse_cents "12.34") (Some 1234);
    e (D.parse_cents "0.5") (Some 50);
    e (D.parse_ticks "12.5000") (Some 125000);
    e (D.parse_cents "1.0") (Some 100);
    e (D.parse_cents "00.10") (Some 10);
    e (D.parse_cents "7") (Some 700);
    e (D.parse_pnl "-0.5") (Some (-50));
    e (D.parse_cents "10000000000000.00") (Some 1_000_000_000_000_000);
    e (D.parse_pnl "-0") (Some 0);
    e (D.parse_pnl "-10000000000000.00") (Some (-1_000_000_000_000_000));
    e (D.parse_bp "100.0000") (Some 1_000_000);
    e (D.parse_micros "1.000001") (Some 1000001));
  Run.register "decimal: parse refuse" (fun () ->
    List.iter
      (fun s -> if D.parse_cents s <> None then failwith (Printf.sprintf "parse_cents %S should be refused" s))
      [ "12.345"; "-0.5"; "-0"; "+1"; " 1"; "1 "; "1e3"; "1_0"; "0x10"; "nan"; "inf"; ""; "-"; "."; "1."; ".5";
        "10000000000000.01"; "99999999999999999999999"; "1.5.2" ];
    Run.eq ~show:show_o (D.parse_pnl "-10000000000000.01") None;
    Run.eq ~show:show_o (D.parse_pnl "--1") None;
    Run.eq ~show:show_o (D.parse_bp "100.0001") None;
    Run.eq ~show:show_o (D.parse_micros "1.0000001") None);
  Run.register "decimal: format" (fun () ->
    let e = Run.eq ~show:Fun.id in
    e (D.format (-5) 2) "-0.05";
    e (D.format 1234 2) "12.34";
    e (D.format 0 4) "0.0000";
    e (D.format 42 0) "42";
    e (D.format (-1234) 2) "-12.34";
    e (D.to_string_micros 1) "0.000001";
    e (D.to_string_cents 1234) "12.34";
    e (D.to_string_ticks 125000) "12.5000";
    e (D.to_string_bp (-10000)) "-1.0000");
  (* the shared parse is safe at the target's width; under melange the aliases' bounds
     are Stdlib.max_int/min_int, so the scaled value must not wrap, natively (63 bits) as at 32 *)
  Run.register "decimal: parse guards the scaled overflow" (fun () ->
    let e = Run.eq ~show:show_o in
    e (D.parse ~scale:2 ~lo:0 ~hi:2147483647 "21474836.99") None;
    e (D.parse ~scale:2 ~lo:0 ~hi:2147483647 "21474836.47") (Some 2147483647);
    e (D.parse ~scale:2 ~lo:(-2147483648) ~hi:2147483647 "-21474836.48") (Some (-2147483648));
    e (D.parse ~scale:2 ~lo:(-2147483648) ~hi:2147483647 "-21474836.49") None;
    e (D.parse ~scale:2 ~lo:(-2147483648) ~hi:2147483647 "21474836.99") None;
    (* the target-wide bounds natively: the same arithmetic at the edge of a native int *)
    let top = string_of_int (max_int / 100) and low = string_of_int (-(min_int / 100)) in
    e (D.parse ~scale:2 ~lo:0 ~hi:max_int (top ^ ".99")) None;
    e (D.parse ~scale:2 ~lo:0 ~hi:max_int (top ^ "." ^ Printf.sprintf "%02d" (max_int mod 100))) (Some max_int);
    e (D.parse ~scale:2 ~lo:min_int ~hi:max_int ("-" ^ low ^ "." ^ Printf.sprintf "%02d" (-(min_int mod 100)))) (Some min_int);
    e (D.parse ~scale:2 ~lo:min_int ~hi:max_int ("-" ^ low ^ ".99")) None;
    e (D.parse ~scale:2 ~lo:min_int ~hi:max_int (top ^ ".99")) None;
    e (D.parse ~scale:2 ~lo:(-10) ~hi:(-5) "-0.07") (Some (-7));
    e (D.parse ~scale:2 ~lo:(-10) ~hi:(-5) "-0.03") None);
  Run.register "decimal: format prints min_int-like values" (fun () ->
    let e = Run.eq ~show:Fun.id in
    e (D.format (-2147483648) 2) "-21474836.48";
    e (D.format 2147483647 2) "21474836.47";
    e (D.format min_int 2) ("-" ^ string_of_int (-(min_int / 100)) ^ "." ^ Printf.sprintf "%02d" (-(min_int mod 100)));
    e (D.format min_int 0) (string_of_int min_int);
    e (D.format (-7) 6) "-0.000007";
    e (D.format max_int 9) (string_of_int (max_int / 1_000_000_000) ^ "." ^ Printf.sprintf "%09d" (max_int mod 1_000_000_000)));
  Run.register "decimal: division" (fun () ->
    let e = Run.eq ~show:string_of_int in
    e (D.div_floor 7 2) 3; e (D.div_ceil 7 2) 4; e (D.div_ceil (-7) 2) (-3); e (D.div_floor (-7) 2) (-4);
    e (D.div_floor 6 2) 3; e (D.div_ceil 6 2) 3; e (D.div_floor (-6) 2) (-3); e (D.div_ceil (-6) 2) (-3);
    Run.fails (fun () -> D.div_floor 1 0);
    Run.fails (fun () -> D.div_ceil 1 (-1));
    Run.fails (fun () -> D.mul_div_floor 1 1 0);
    Run.fails (fun () -> D.mul_div_floor 1 1 1_000_000_001));
  Run.register "decimal: mul_div_floor exact" (fun () ->
    let st = Random.State.make [| 42 |] in
    let big = 1_000_000_000_000_000 in
    let draw () = Random.State.int_in_range st ~min:(-big) ~max:big in
    let ss = [| 1; 7; 10000; 100_000_000; 999_999_999 |] in
    let lo = Z.of_int min_int and hi = Z.of_int max_int in
    for i = 1 to 2000 do
      (* mix of magnitudes so both the small and the overflowing paths are covered *)
      let a = draw () and b = if i mod 3 = 0 then draw () / 1000 else draw () in
      let s = ss.(i mod 5) in
      let prod_z = Z.mul (Z.of_int a) (Z.of_int b) in
      let q = Z.fdiv prod_z (Z.of_int s) in
      let fits = Z.geq q lo && Z.leq q hi in
      (match checked_mul a b with
       | Some p -> Run.eq ~show:show_o (D.mul_div_floor a b s) (Some (D.div_floor p s))
       | None -> ());
      match D.mul_div_floor a b s with
      | None -> if fits then failwith (Printf.sprintf "None but fits: %d %d %d" a b s)
      | Some r ->
          if not fits then failwith (Printf.sprintf "Some but out of range: %d %d %d" a b s);
          let rs = Z.mul (Z.of_int r) (Z.of_int s) in
          if not (Z.leq rs prod_z && Z.lt prod_z (Z.add rs (Z.of_int s))) then
            failwith (Printf.sprintf "inequality: %d %d %d -> %d" a b s r)
    done;
    (* extremes, including cancellation near the range edge *)
    List.iter
      (fun (a, b, s) ->
        let prod_z = Z.mul (Z.of_int a) (Z.of_int b) in
        let q = Z.fdiv prod_z (Z.of_int s) in
        let fits = Z.geq q lo && Z.leq q hi in
        match D.mul_div_floor a b s with
        | None -> if fits then failwith (Printf.sprintf "None but fits: %d %d %d" a b s)
        | Some r ->
            if not (fits && Z.equal (Z.of_int r) q) then failwith (Printf.sprintf "extreme: %d %d %d -> %d" a b s r))
      [ (max_int, 1, 1); (min_int, 1, 1); (max_int, -1, 1); (min_int, -1, 1); (max_int, 2, 2); (min_int, 3, 3);
        (max_int, max_int, 1_000_000_000); (min_int, min_int, 999_999_999); (max_int, min_int, 1_000_000_000);
        (3_000_000_000, 3_000_000_000, 1_000_000_000); (-3_000_000_000, 3_000_000_000, 1_000_000_000);
        (4_000_000_000_000_000_000, 1_000_000_000, 1_000_000_000); (-4_000_000_000_000_000_000, 1_000_000_000, 1_000_000_000);
        (4_611_686_018_427_387_903, 1_000_000_000, 1_000_000_000); (-4_611_686_018_427_387_904, 1_000_000_000, 1_000_000_000) ]);
  (* the fit decision near the edge. Triples whose exact quotient lies
     within 10^6 of +-2^62 (the int range is [-2^62, 2^62 - 1]), Zarith-checked: None exactly when
     the quotient does not fit, else the exact floor. *)
  Run.register "decimal: mul_div_floor near the 2^62 edge" (fun () ->
    let st = Random.State.make [| 4062 |] in
    let lo = Z.of_int min_int and hi = Z.of_int max_int in
    let edge = Z.shift_left Z.one 62 and band = Z.of_int 1_000_000 in
    let accepted = ref 0 and fit = ref 0 and nofit = ref 0 and tries = ref 0 in
    while !accepted < 20_000 do
      incr tries;
      if !tries > 1_000_000 then failwith "near-edge band: too few draws accepted";
      let s = Random.State.int_in_range st ~min:1 ~max:1_000_000_000 in
      let b = Random.State.int_in_range st ~min:1 ~max:(1 lsl 30) * if Random.State.bool st then 1 else -1 in
      let side = if Random.State.bool st then edge else Z.neg edge in
      let target = Z.add side (Z.of_int (Random.State.int_in_range st ~min:(-1_000_000) ~max:1_000_000)) in
      let a_z = Z.fdiv (Z.mul target (Z.of_int s)) (Z.of_int b) in
      if Z.fits_int a_z then begin
        let a = Z.to_int a_z in
        let q = Z.fdiv (Z.mul a_z (Z.of_int b)) (Z.of_int s) in
        if Z.leq (Z.abs (Z.sub (Z.abs q) edge)) band then begin
          incr accepted;
          let fits = Z.geq q lo && Z.leq q hi in
          if fits then incr fit else incr nofit;
          match D.mul_div_floor a b s with
          | None -> if fits then failwith (Printf.sprintf "near edge, None but fits: %d %d %d" a b s)
          | Some r -> if not (fits && Z.equal (Z.of_int r) q) then failwith (Printf.sprintf "near edge: %d %d %d -> %d" a b s r)
        end
      end
    done;
    (* both sides of the edge are exercised *)
    if !fit < 1000 || !nofit < 1000 then failwith (Printf.sprintf "near-edge band lopsided: %d fit, %d not" !fit !nofit));
  Run.register "decimal: scale products" (fun () ->
    let e = Run.eq ~show:string_of_int in
    e (D.mul_bp 1_000_000_000_000_000 1_000_000) 100_000_000_000_000_000;
    e (D.mul_bp 100 (-10000)) (-100);
    e (D.mul_bp 100 5000) 50;
    e (D.mul_bp_ticks 100_000_000_000 1_000_000) 10_000_000_000_000;
    e (D.notional 1_000_000_000_000 100_000_000_000) 1_000_000_000_000_000;
    e (D.notional 500_000 2_461_300) 12306;
    e (D.pnl_of_cents 5) 5;
    Run.eq ~show:show_o (D.cents_of_pnl_opt (-1)) None;
    Run.eq ~show:show_o (D.cents_of_pnl_opt 7) (Some 7));
  Run.register "decimal: hooks" (fun () ->
    let e = Run.eq ~show:show_r in
    e (D.cents_of_yojson (`String "12.34")) (Ok 1234);
    e (D.cents_of_yojson (`Int 12)) (Ok 1200);
    e (D.cents_of_yojson (`Float 0.1)) (Ok 10);
    e (D.ticks_of_yojson (`Float 1.005)) (Ok 10050);
    e (D.pnl_of_yojson (`Int (-3))) (Ok (-300));
    if not (is_err (D.cents_of_yojson (`Float 1.005))) then failwith "1.005 cents";
    if not (is_err (D.cents_of_yojson (`Float nan))) then failwith "nan";
    if not (is_err (D.cents_of_yojson (`Float infinity))) then failwith "inf";
    if not (is_err (D.cents_of_yojson (`Int max_int))) then failwith "huge int";
    if not (is_err (D.cents_of_yojson (`Int (-1)))) then failwith "neg cents";
    if not (is_err (D.cents_of_yojson `Null)) then failwith "null";
    Run.eq ~show:show_r (D.cents_of_yojson (`Float 1.005)) (Error "expected a decimal with at most 2 fraction digits");
    e (D.micros_of_yojson (`Float 1e-05)) (Ok 10);
    e (D.micros_of_yojson (`Float 5e-05)) (Ok 50);
    if not (is_err (D.micros_of_yojson (`Float 1e-07))) then failwith "1e-07 micros";
    e (D.cents_of_yojson (`Float 1e3)) (Ok 100000);
    e (D.ticks_of_yojson (`Float 1.5e2)) (Ok 1500000);
    e (D.cents_of_yojson (`Float (-0.0))) (Ok 0);
    Run.eq (D.cents_to_yojson 1234) (`String "12.34");
    Run.eq ~show:show_r (D.micros_of_sexp (D.micros_to_sexp 1234567)) (Ok 1234567);
    Run.eq ~show:show_r (D.bp_of_sexp (D.bp_to_sexp (-250))) (Ok (-250));
    if not (is_err (D.cents_of_sexp (Sexplib0.Sexp.List []))) then failwith "sexp list";
    Run.eq ~show:Fun.id (Format.asprintf "%a" D.pp_cents 1234) "12.34";
    Run.eq (D.equal_cents 1 1) true;
    Run.eq (D.compare_ticks 1 2 < 0) true;
    Run.eq (D.hash_fold_bp 0 5 = Nl_rt.Hash.fold_int 0 5) true);
  Run.register "decimal: gen in range" (fun () ->
    let st = Random.State.make [| 7 |] in
    for _ = 1 to 1000 do
      let v = QCheck2.Gen.generate1 ~rand:st D.gen_cents in
      if v < 0 || v > 1_000_000_000_000_000 then failwith "gen_cents out of range";
      let w = QCheck2.Gen.generate1 ~rand:st D.gen_bp in
      if w < -1_000_000 || w > 1_000_000 then failwith "gen_bp out of range"
    done)
