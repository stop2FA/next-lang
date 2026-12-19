(* Nl_rt.Time core — µs instants, durations, Hinnant civil dates, strict RFC 3339, ISO weeks, the deriver
   hooks. *)
module T = Nl_rt.Time

let show_o = function None -> "None" | Some n -> "Some " ^ string_of_int n
let show_ymd (y, m, d) = Printf.sprintf "(%d, %d, %d)" y m d
let show_pair (a, b) = Printf.sprintf "(%d, %d)" a b

let show_row = function
  | Ok n -> "Ok " ^ string_of_int n
  | Error (`Json_error m) -> "Error (`Json_error " ^ Printf.sprintf "%S" m ^ ")"

let show_srow = function
  | Ok n -> "Ok " ^ string_of_int n
  | Error (`Sexp_error m) -> "Error (`Sexp_error " ^ Printf.sprintf "%S" m ^ ")"

let instant_row = "expected an RFC 3339 timestamp with an offset, e.g. \"2026-12-01T03:00:00Z\""
let date_row = "expected a date YYYY-MM-DD"
let duration_row = "expected a duration like \"PT90S\""

let core () =
  Run.register "time: civil_roundtrip_all" (fun () ->
    (* every day 0000-01-01 .. 9999-12-31: days_from_civil is consecutive and civil_from_days inverts it *)
    let prev = ref (T.days_from_civil 0 1 1 - 1) in
    Run.eq ~show:string_of_int (!prev + 1) (-719528);
    for y = 0 to 9999 do
      for m = 1 to 12 do
        for d = 1 to T.date_days_in_month y m do
          let n = T.days_from_civil y m d in
          if n <> !prev + 1 then failwith (Printf.sprintf "%04d-%02d-%02d: %d after %d" y m d n !prev);
          let y', m', d' = T.civil_from_days n in
          if y' <> y || m' <> m || d' <> d then failwith (Printf.sprintf "%04d-%02d-%02d: back to %s" y m d (show_ymd (y', m', d')));
          prev := n
        done
      done
    done;
    Run.eq ~show:string_of_int !prev (T.days_from_civil 10000 1 1 - 1);
    Run.eq ~show:string_of_int (!prev - T.days_from_civil 0 1 1 + 1) 3_652_425);
  Run.register "time: civil_vectors" (fun () ->
    let e = Run.eq ~show:string_of_int in
    e (T.days_from_civil 1970 1 1) 0;
    e (T.days_from_civil 2000 3 1) 11017;
    e (T.days_from_civil 0 3 1) (-719468);
    e (T.days_from_civil 1969 12 31) (-1);
    Run.eq ~show:show_ymd (T.civil_from_days 0) (1970, 1, 1);
    Run.eq ~show:show_ymd (T.civil_from_days (-1)) (1969, 12, 31);
    Run.eq ~show:show_ymd (T.civil_from_days (-719468)) (0, 3, 1);
    (* beyond the RFC 3339 range the algorithm stays exact (negative eras) *)
    Run.eq ~show:show_ymd (T.civil_from_days (T.days_from_civil (-1) 12 31)) (-1, 12, 31);
    Run.eq ~show:show_ymd (T.civil_from_days (T.days_from_civil (-400) 2 29)) (-400, 2, 29);
    e (T.fdiv (-7) 2) (-4); e (T.fdiv 7 2) 3; e (T.fdiv (-6) 2) (-3); e (T.fdiv 7 (-2)) (-4);
    e (T.fmod (-7) 2) 1; e (T.fmod 7 2) 1; e (T.fmod (-1) 1_000_000) 999_999; e (T.fmod 7 (-2)) (-1));
  Run.register "time: weekday" (fun () ->
    Run.eq ~show:string_of_int (T.iso_weekday_of_days 0) 4;
    Run.eq ~show:string_of_int (T.iso_weekday_of_days (-1)) 3;
    Run.eq ~show:string_of_int (T.iso_weekday_of_days (T.days_from_civil 2026 11 8)) 7;
    Run.eq ~show:string_of_int (T.iso_weekday_of_days (T.days_from_civil 2026 11 9)) 1;
    Run.eq (T.date_weekday 0) T.Thu;
    Run.eq (T.date_weekday (T.days_from_civil 2026 11 8)) T.Sun;
    Run.eq (T.date_weekday (T.days_from_civil 2026 11 9)) T.Mon;
    Run.eq ~show:string_of_int (T.date_iso_weekday (T.days_from_civil 2026 11 14)) 6);
  Run.register "time: iso_week" (fun () ->
    let w y m d = T.date_iso_week (T.days_from_civil y m d) in
    Run.eq ~show:show_pair (w 2026 1 1) (2026, 1);
    Run.eq ~show:show_pair (w 2027 1 1) (2026, 53);
    Run.eq ~show:show_pair (w 2021 1 3) (2020, 53);
    Run.eq ~show:show_pair (w 2021 1 4) (2021, 1);
    Run.eq ~show:show_pair (w 2024 12 30) (2025, 1);
    Run.eq ~show:show_pair (w 2026 12 31) (2026, 53);
    Run.eq ~show:show_pair (w 2025 12 28) (2025, 52));
  Run.register "time: add_months_clamped" (fun () ->
    let e = Run.eq ~show:(fun d -> T.date_to_string d) in
    let d y m dd = T.days_from_civil y m dd in
    e (T.date_add_months_clamped (d 2026 1 31) 1) (d 2026 2 28);
    e (T.date_add_months_clamped (d 2024 1 31) 1) (d 2024 2 29);
    e (T.date_add_months_clamped (d 2026 3 31) (-1)) (d 2026 2 28);
    e (T.date_add_months_clamped (d 2026 11 15) 2) (d 2027 1 15);
    e (T.date_add_months_clamped (d 2026 1 15) (-13)) (d 2024 12 15);
    e (T.date_add_months_clamped (d 2026 5 31) 0) (d 2026 5 31);
    Run.eq ~show:string_of_int (T.date_add_days (d 2026 12 31) 1) (d 2027 1 1);
    Run.eq ~show:string_of_int (T.date_days_between (d 2026 1 1) (d 2027 1 1)) 365);
  Run.register "time: leap_day_bounds" (fun () ->
    let e = Run.eq ~show:show_o in
    e (T.date_of_ymd 2024 2 29) (Some (T.days_from_civil 2024 2 29));
    e (T.date_of_ymd 2023 2 29) None;
    e (T.date_of_ymd 1900 2 29) None;
    e (T.date_of_ymd 2000 2 29) (Some (T.days_from_civil 2000 2 29));
    e (T.instant_parse "2023-02-29T00:00:00Z") None;
    e (T.date_of_ymd 2026 4 31) None;
    e (T.date_of_ymd 2026 13 1) None;
    e (T.date_of_ymd 2026 0 1) None;
    e (T.date_of_ymd 2026 1 0) None;
    e (T.date_of_ymd (-1) 1 1) None;
    e (T.date_of_ymd 10000 1 1) None;
    e (T.date_of_ymd 0 1 1) (Some (-719528));
    e (T.date_of_ymd 9999 12 31) (Some (T.days_from_civil 9999 12 31));
    Run.eq (T.date_leap_year 2024) true; Run.eq (T.date_leap_year 1900) false;
    Run.eq (T.date_leap_year 2000) true; Run.eq (T.date_leap_year 2023) false; Run.eq (T.date_leap_year 0) true;
    Run.eq ~show:string_of_int (T.date_days_in_month 2024 2) 29;
    Run.eq ~show:string_of_int (T.date_days_in_month 2023 2) 28;
    Run.eq ~show:string_of_int (T.date_days_in_month 2023 4) 30;
    Run.eq ~show:string_of_int (T.date_days_in_month 2023 12) 31;
    Run.eq ~show:string_of_int (T.date_days_in_month 2023 13) 0;
    Run.eq ~show:string_of_int (T.date_days_in_month 2023 0) 0);
  Run.register "time: parse_accept" (fun () ->
    let e = Run.eq ~show:show_o in
    e (T.instant_parse "2026-12-01T03:00:00Z") (Some 1796094000000000);
    Run.eq ~show:Fun.id (T.instant_to_string 1764558000000000) "2025-12-01T03:00:00Z";
    e (T.instant_parse "2026-01-01T00:00:00.123456789Z") (Some 1767225600123456);
    e (T.instant_parse "2026-12-01T03:00:00-00:00") (T.instant_parse "2026-12-01T03:00:00Z");
    e (T.instant_parse "2026-12-01T03:00:00+00:00") (Some 1796094000000000);
    e (T.instant_parse "2026-11-30T19:00:00-08:00") (Some 1796094000000000);
    e (T.instant_parse "2026-12-01T08:30:00+05:30") (Some 1796094000000000);
    e (T.instant_parse "1970-01-01T00:00:00Z") (Some 0);
    e (T.instant_parse "1970-01-01T00:00:00.5Z") (Some 500000);
    e (T.instant_parse "1970-01-01T00:00:00.000001Z") (Some 1);
    e (T.instant_parse "1970-01-01T00:00:00.1234567Z") (Some 123456);
    e (T.instant_parse "1970-01-01T00:00:00.12Z") (Some 120000);
    e (T.instant_parse "2026-12-31T23:59:59+23:59") (T.instant_parse "2026-12-31T00:00:59Z");
    e (T.date_parse "2026-12-01") (Some (T.days_from_civil 2026 12 1));
    e (T.date_parse "0000-01-01") (Some (-719528)));
  Run.register "time: parse_reject_table" (fun () ->
    List.iter
      (fun s -> if T.instant_parse s <> None then failwith (Printf.sprintf "instant_parse %S should be None" s))
      [ "2026-12-01t03:00:00Z"; "2026-12-01T03:00:00z"; "2026-12-01T03:00:00"; "2026-12-01T03:00:60Z";
        "2026-04-31T00:00:00Z"; "2026-01-45T00:00:00Z"; "2026-13-01T00:00:00Z"; "2026-12-01T03:00:00.1234567890Z";
        "2026-12-01T03:00:00Z "; " 2026-12-01T03:00:00Z"; "2026-12-01T03:00:00+5:30";
        (* hour 24, a leap second, an offset of 24 hours *)
        "2026-01-01T24:00:00Z"; "2026-12-31T23:59:60Z"; "2026-01-01T00:00:00+24:00";
        (* more shape errors *)
        ""; "2026-12-01"; "2026-12-01T03:00Z"; "2026-12-01T03:00:00.Z"; "2026-12-01 03:00:00Z"; "2026-12-01T03:00:00+0530";
        "2026-12-01T03:00:00+05:60"; "2026-12-01T03:60:00Z"; "+2026-12-01T03:00:00Z"; "-001-12-01T03:00:00Z";
        "2026-12-01T03:00:00ZZ"; "2026-12-01T03:00:00+05:30Z"; "2026-12-01T03:00:00.12a3Z"; "2026-1a-01T03:00:00Z";
        "２026-12-01T03:00:00Z"; "2026-12-01T03:00:00.+05:00"; "2026_12-01T03:00:00Z"; "2026-12-01T03:00:00 Z" ];
    List.iter
      (fun s -> if T.date_parse s <> None then failwith (Printf.sprintf "date_parse %S should be None" s))
      [ ""; "2026-12-1"; "2026-02-29"; "2026-12-01T00:00:00Z"; " 2026-12-01"; "2026-12-01 "; "20261201"; "2026/12/01";
        "2026-13-01"; "2026-00-10"; "2026-01-00"; "+2026-12-01" ]);
  Run.register "time: printer_digits" (fun () ->
    let e = Run.eq ~show:Fun.id in
    e (T.instant_to_string 1796094000000000) "2026-12-01T03:00:00Z";
    e (T.instant_to_string (1796094000000000 + 120000)) "2026-12-01T03:00:00.120Z";
    e (T.instant_to_string (1796094000000000 + 120001)) "2026-12-01T03:00:00.120001Z";
    e (T.instant_to_string 0) "1970-01-01T00:00:00Z";
    e (T.instant_to_string 1) "1970-01-01T00:00:00.000001Z";
    e (T.instant_to_string 1000) "1970-01-01T00:00:00.001Z";
    e (T.fraction_digits 0) ""; e (T.fraction_digits 120000) ".120"; e (T.fraction_digits 120001) ".120001";
    e (T.fraction_digits 999000) ".999"; e (T.fraction_digits 1) ".000001";
    e (T.date_to_string (T.days_from_civil 2026 3 8)) "2026-03-08";
    e (T.date_to_string (-719528)) "0000-01-01";
    (* print then parse is the identity over a spread of instants *)
    let st = Random.State.make [| 8 |] in
    let lo = T.days_from_civil 0 1 1 * 86_400_000_000 and hi = (T.days_from_civil 10000 1 1 * 86_400_000_000) - 1 in
    for _ = 1 to 20_000 do
      let v = Random.State.int_in_range st ~min:lo ~max:hi in
      let v = if Random.State.bool st then v - (v mod 1000) else v in
      Run.eq ~show:show_o (T.instant_parse (T.instant_to_string v)) (Some v)
    done);
  Run.register "time: duration_grammar" (fun () ->
    let e = Run.eq ~show:show_o in
    e (T.duration_parse "PT90S") (Some 90_000_000);
    e (T.duration_parse "PT0.5S") (Some 500_000);
    e (T.duration_parse "-PT1.000001S") (Some (-1_000_001));
    e (T.duration_parse "PT0S") (Some 0);
    e (T.duration_parse "-PT0S") (Some 0);
    e (T.duration_parse "PT1.123456S") (Some 1_123_456);
    List.iter
      (fun s -> Run.eq ~show:Fun.id (T.duration_to_string (Option.get (T.duration_parse s))) s)
      [ "PT90S"; "PT0.500S"; "PT1.000001S"; "-PT1.000001S"; "PT0S"; "PT86400S"; "-PT0.250S"; "PT1.120S"; "-PT1.500S" ];
    (* the printer follows the 0/3/6-digit rule, so shorter fractions print padded *)
    List.iter
      (fun (s, printed) -> Run.eq ~show:Fun.id (T.duration_to_string (Option.get (T.duration_parse s))) printed)
      [ ("PT0.5S", "PT0.500S"); ("-PT0.25S", "-PT0.250S"); ("PT1.12S", "PT1.120S"); ("PT1.1234S", "PT1.123400S") ];
    Run.eq ~show:Fun.id (T.duration_to_string 500_000) "PT0.500S";
    Run.eq ~show:Fun.id (T.duration_to_string 1_000_001) "PT1.000001S";
    Run.eq ~show:Fun.id (T.duration_to_string 90_000_000) "PT90S";
    Run.eq ~show:Fun.id (T.duration_to_string 0) "PT0S";
    List.iter
      (fun s -> if T.duration_parse s <> None then failwith (Printf.sprintf "duration_parse %S should be None" s))
      [ "PT01S"; "PT1.1234567S"; "P1D"; "PT-1S"; ""; "PT"; "PTS"; "PT.5S"; "PT1.S"; "pt1s"; "PT1s"; "+PT1S"; "--PT1S";
        "PT1M"; "PT1H"; " PT1S"; "PT1S "; "PT1,5S"; "PT1.5.5S"; "PT00S"; "PT99999999999999999999S" ];
    (* the full int range round-trips, min_int included *)
    List.iter
      (fun v -> Run.eq ~show:show_o (T.duration_parse (T.duration_to_string v)) (Some v))
      [ max_int; min_int; max_int - 1; min_int + 1; 1; -1; 999_999; -999_999 ];
    e (T.duration_parse "PT4611686018427.387904S") None;
    e (T.duration_parse "-PT4611686018427.387904S") (Some min_int);
    e (T.duration_parse "PT4611686018428S") None);
  Run.register "time: negative_floor" (fun () ->
    (* negative values round toward negative infinity *)
    Run.eq ~show:Fun.id (T.instant_to_string (T.instant_of_unix_us (-1))) "1969-12-31T23:59:59.999999Z";
    Run.eq ~show:string_of_int (T.duration_to_seconds (T.duration_of_ms (-1500))) (-2);
    Run.eq ~show:Fun.id (T.duration_to_string (T.duration_of_us (-1500000))) "-PT1.500S";
    Run.eq ~show:show_o (T.instant_parse "1969-12-31T23:59:59.9999999Z") (Some (-1));
    Run.eq ~show:string_of_int (T.instant_to_unix_seconds (-1)) (-1);
    Run.eq ~show:string_of_int (T.instant_to_unix_ms (-1)) (-1);
    Run.eq ~show:string_of_int (T.instant_to_unix_ms (-1000)) (-1);
    Run.eq ~show:string_of_int (T.instant_to_unix_ms (-1001)) (-2);
    Run.eq ~show:string_of_int (T.duration_to_ms (-1)) (-1);
    Run.eq ~show:string_of_int (T.duration_to_seconds (-1_000_000)) (-1);
    Run.eq ~show:Fun.id (T.instant_to_string (-500_000)) "1969-12-31T23:59:59.500Z");
  Run.register "time: year_bounds" (fun () ->
    (* the first and last instants of years 0000 to 9999 *)
    let lo = -62167219200000000 and hi = 253402300799999999 in
    Run.eq ~show:show_o (T.instant_parse "0000-01-01T00:00:00Z") (Some lo);
    Run.eq ~show:show_o (T.instant_parse "9999-12-31T23:59:59.999999Z") (Some hi);
    Run.eq ~show:Fun.id (T.instant_to_string (hi + 1)) "+10000-01-01T00:00:00Z";
    Run.eq ~show:show_o (T.instant_parse "+10000-01-01T00:00:00Z") None;
    (* the decoder takes only what the printer prints in range, so the UTC instant after
       the offset must lie in [0000-01-01T00:00:00Z, 10000-01-01T00:00:00Z) *)
    Run.eq ~show:show_o (T.instant_parse "0000-01-01T00:00:00+01:00") None;
    Run.eq ~show:show_o (T.instant_parse "9999-12-31T23:59:59-08:00") None;
    Run.eq ~show:show_o (T.instant_parse "9999-12-31T23:59:59.999999-00:01") None;
    Run.eq ~show:show_o (T.instant_parse "0000-01-01T00:59:59.999999+01:00") None;
    Run.eq ~show:show_o (T.instant_parse "0000-01-01T01:00:00+01:00") (Some lo);
    Run.eq ~show:show_o (T.instant_parse "9999-12-31T15:59:59.999999-08:00") (Some hi);
    Run.eq ~show:show_o (T.instant_parse "0000-01-01T00:00:00-01:00") (Some (lo + 3_600_000_000));
    (* out-of-range ints, made only by arithmetic, still print the expanded form, which is never read back *)
    Run.eq ~show:Fun.id (T.instant_to_string (lo - 3_600_000_000)) "-0001-12-31T23:00:00Z";
    Run.eq ~show:show_o (T.instant_parse "-0001-12-31T23:00:00Z") None;
    (* any offset form of an in-range instant re-encodes to a string the decoder reads back *)
    let st = Random.State.make [| 12 |] in
    for _ = 1 to 20_000 do
      let v = Random.State.int_in_range st ~min:lo ~max:hi in
      let o = Random.State.int_in_range st ~min:(-1439) ~max:1439 in
      let s = T.datetime_to_rfc3339 (T.datetime_in_zone (Option.get (T.tz_fixed (o * 60))) v) in
      match T.instant_parse s with
      | None -> ()
      | Some w -> Run.eq ~show:show_o (T.instant_parse (T.instant_to_string w)) (Some w)
    done;
    Run.eq ~show:Fun.id (T.instant_to_string lo) "0000-01-01T00:00:00Z";
    Run.eq ~show:Fun.id (T.instant_to_string hi) "9999-12-31T23:59:59.999999Z";
    Run.eq ~show:Fun.id (T.date_to_string (T.days_from_civil 10000 1 1)) "+10000-01-01";
    Run.eq ~show:Fun.id (T.date_to_string (T.days_from_civil (-1) 12 31)) "-0001-12-31";
    (* the int range itself prints without failing *)
    ignore (T.instant_to_string max_int);
    ignore (T.instant_to_string min_int));
  Run.register "time: float_seconds" (fun () ->
    let e = Run.eq ~show:show_o in
    e (T.instant_of_float_seconds Float.nan) None;
    e (T.instant_of_float_seconds Float.infinity) None;
    e (T.instant_of_float_seconds Float.neg_infinity) None;
    e (T.instant_of_float_seconds (2.0 ** 62.)) None;
    e (T.instant_of_float_seconds (-.(2.0 ** 62.))) None;
    e (T.instant_of_float_seconds (-0.5)) (Some (-500000));
    e (T.instant_of_float_seconds 1.5) (Some 1_500_000);
    e (T.instant_of_float_seconds 0.0) (Some 0);
    e (T.instant_of_float_seconds 1796094000.0) (Some 1796094000000000);
    e (T.instant_of_float_seconds (-0.0000001)) (Some (-1));
    Run.eq (T.instant_to_float_seconds 1_500_000) 1.5);
  Run.register "time: instant and duration arithmetic" (fun () ->
    let e = Run.eq ~show:string_of_int in
    e T.instant_epoch 0; e T.duration_zero 0;
    e (T.instant_of_unix_seconds 3) 3_000_000; e (T.instant_of_unix_ms 3) 3_000; e (T.instant_of_unix_us 3) 3;
    e (T.instant_to_unix_seconds 3_999_999) 3; e (T.instant_to_unix_ms 3_999) 3; e (T.instant_to_unix_us 3) 3;
    e (T.instant_diff 10 3) 7; e (T.instant_add 10 3) 13; e (T.instant_sub 10 3) 7;
    Run.eq (T.instant_before 1 2) true; Run.eq (T.instant_before 2 2) false;
    Run.eq (T.instant_after 3 2) true; Run.eq (T.instant_after 2 2) false;
    (let w = T.instant_within and h = T.duration_of_hours 1 in
     let a = T.instant_of_unix_seconds 1_000_000 in
     Run.eq (w a (T.instant_add a h) h) true; Run.eq (w (T.instant_add a h) a h) true;
     Run.eq (w a (T.instant_add a (T.duration_add h 1)) h) false; Run.eq (w (T.instant_add a (T.duration_add h 1)) a h) false;
     Run.eq (w a a T.duration_zero) true; Run.eq (w a a (T.duration_neg h)) false;
     Run.eq (w a (T.instant_add a h) (T.duration_neg h)) false;
     Run.eq (w a (T.instant_add a (T.duration_of_days 30)) h) false;
     Run.eq (w a (T.instant_add a (T.duration_of_ms 4_294_967_296)) h) false;
     Run.eq (w a (T.instant_add a (T.duration_of_minutes 59)) h) true;
     Run.eq (T.duration_to_ms (T.duration_of_days 30)) 2_592_000_000);
    e (T.instant_min 1 2) 1; e (T.instant_max 1 2) 2; e (T.instant_min (-5) 2) (-5);
    e (T.duration_of_us 7) 7; e (T.duration_of_ms 7) 7_000; e (T.duration_of_seconds 7) 7_000_000;
    e (T.duration_of_minutes 2) 120_000_000; e (T.duration_of_hours 1) 3_600_000_000; e (T.duration_of_days 1) 86_400_000_000;
    e (T.duration_to_us 5) 5; e (T.duration_to_ms 1999) 1; e (T.duration_to_seconds 1_999_999) 1;
    e (T.duration_add 2 3) 5; e (T.duration_sub 2 3) (-1); e (T.duration_neg 4) (-4); e (T.duration_abs (-4)) 4;
    e (T.duration_abs 4) 4; e (T.duration_scale 3 (-2)) (-6);
    Run.eq (T.duration_shorter 1 2) true; Run.eq (T.duration_longer 1 2) false;
    Run.eq (T.duration_negative (-1)) true; Run.eq (T.duration_negative 0) false;
    e (T.date_year (T.days_from_civil 2026 11 8)) 2026; e (T.date_month (T.days_from_civil 2026 11 8)) 11;
    e (T.date_day (T.days_from_civil 2026 11 8)) 8;
    Run.eq (T.date_before 1 2) true; Run.eq (T.date_after 1 2) false;
    e (T.date_of_epoch_days 9) 9; e (T.date_to_epoch_days 9) 9);
  Run.register "time: json_rows" (fun () ->
    (* a JSON number is refused, the rows are verbatim *)
    let e = Run.eq ~show:show_row in
    e (T.instant_t_of_yojson_row (`String "2026-12-01T03:00:00Z")) (Ok 1796094000000000);
    e (T.instant_t_of_yojson_row (`Int 1764558000)) (Error (`Json_error instant_row));
    e (T.instant_t_of_yojson_row (`Float 1764558000.0)) (Error (`Json_error instant_row));
    e (T.instant_t_of_yojson_row (`String "2026-12-01T03:00:00")) (Error (`Json_error instant_row));
    e (T.instant_t_of_req_json (`String "2026-12-01T03:00:00Z")) (Ok 1796094000000000);
    e (T.instant_t_of_req_json (`Int 1764558000)) (Error (`Json_error instant_row));
    e (T.date_t_of_yojson_row (`String "2026-12-01")) (Ok (T.days_from_civil 2026 12 1));
    e (T.date_t_of_yojson_row (`Int 20261201)) (Error (`Json_error date_row));
    e (T.date_t_of_yojson_row (`String "2026-02-30")) (Error (`Json_error date_row));
    e (T.date_t_of_req_json (`Intlit "20261201")) (Error (`Json_error date_row));
    e (T.duration_t_of_yojson_row (`String "PT90S")) (Ok 90_000_000);
    e (T.duration_t_of_yojson_row (`Int 90)) (Error (`Json_error duration_row));
    e (T.duration_t_of_yojson_row `Null) (Error (`Json_error duration_row));
    e (T.duration_t_of_req_json (`Float 1.5)) (Error (`Json_error duration_row));
    Run.eq (T.instant_t_to_yojson 1796094000120000) (`String "2026-12-01T03:00:00.120Z");
    Run.eq (T.date_t_to_yojson 0) (`String "1970-01-01");
    Run.eq (T.duration_t_to_yojson 90_000_000) (`String "PT90S");
    (* sexp: an atom of the same text *)
    Run.eq (T.instant_t_to_sexp 0) (Sexplib0.Sexp.Atom "1970-01-01T00:00:00Z");
    let s = Run.eq ~show:show_srow in
    s (T.instant_t_of_sexp_row (Sexplib0.Sexp.Atom "1970-01-01T00:00:00Z")) (Ok 0);
    s (T.instant_t_of_sexp_row (Sexplib0.Sexp.List [])) (Error (`Sexp_error instant_row));
    s (T.date_t_of_sexp_row (T.date_t_to_sexp 5)) (Ok 5);
    s (T.date_t_of_sexp_row (Sexplib0.Sexp.Atom "5")) (Error (`Sexp_error date_row));
    s (T.duration_t_of_sexp_row (T.duration_t_to_sexp (-1_500_000))) (Ok (-1_500_000));
    s (T.duration_t_of_sexp_row (Sexplib0.Sexp.Atom "90")) (Error (`Sexp_error duration_row)));
  Run.register "time: weekday_hooks" (fun () ->
    (* a weekday is the bare string "Mon".."Sun"; the decoders are strict, exact case *)
    let all = [ T.Mon; T.Tue; T.Wed; T.Thu; T.Fri; T.Sat; T.Sun ] in
    let names = [ "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" ] in
    let err = "expected a weekday Mon..Sun" in
    List.iter2
      (fun w n ->
        Run.eq ~show:Fun.id (Format.asprintf "%a" T.date_pp_weekday w) n;
        Run.eq (T.date_weekday_to_yojson w) (`String n);
        Run.eq (T.date_weekday_to_sexp w) (Sexplib0.Sexp.Atom n);
        Run.eq (T.date_weekday_of_yojson_row (`String n)) (Ok w);
        Run.eq (T.date_weekday_of_req_json (`String n)) (Ok w);
        Run.eq (T.date_weekday_of_sexp_row (Sexplib0.Sexp.Atom n)) (Ok w);
        Run.eq (T.date_equal_weekday w w) true)
      all names;
    List.iter
      (fun s ->
        Run.eq (T.date_weekday_of_yojson_row (`String s)) (Error (`Json_error err));
        Run.eq (T.date_weekday_of_req_json (`String s)) (Error (`Json_error err));
        Run.eq (T.date_weekday_of_sexp_row (Sexplib0.Sexp.Atom s)) (Error (`Sexp_error err)))
      [ "mon"; "Monday"; "MON"; " Mon"; "Mon "; ""; "1" ];
    Run.eq (T.date_weekday_of_yojson_row (`Int 1)) (Error (`Json_error err));
    Run.eq (T.date_weekday_of_sexp_row (Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "Mon" ])) (Error (`Sexp_error err));
    (* compare is ISO order, Monday first; equal and hash follow it *)
    Run.eq (T.date_compare_weekday T.Mon T.Sun) (-1);
    Run.eq (T.date_compare_weekday T.Sun T.Sat) 1;
    Run.eq (T.date_compare_weekday T.Wed T.Wed) 0;
    Run.eq (T.date_equal_weekday T.Mon T.Tue) false;
    Run.eq ~show:string_of_int (T.date_hash_fold_weekday 7 T.Wed) (T.date_hash_fold_t 7 3);
    let st = Random.State.make [| 9 |] in
    let seen = Hashtbl.create 7 in
    for _ = 1 to 500 do Hashtbl.replace seen (QCheck2.Gen.generate1 ~rand:st T.date_gen_weekday) () done;
    Run.eq ~show:string_of_int (Hashtbl.length seen) 7);
  Run.register "time: show eq compare hash hooks" (fun () ->
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.instant_pp_t 1796094000000000) "2026-12-01T03:00:00Z";
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.duration_pp_t (-1_500_000)) "-PT1.500S";
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.date_pp_t 0) "1970-01-01";
    Run.eq (T.instant_equal_t 1 1) true; Run.eq (T.duration_equal_t 1 2) false; Run.eq (T.date_equal_t 3 3) true;
    Run.eq (T.instant_compare_t 1 2) (-1); Run.eq (T.duration_compare_t 2 1) 1; Run.eq (T.date_compare_t 2 2) 0;
    Run.eq (T.instant_hash_fold_t 0 5) (Nl_rt.Decimal.hash_fold_cents 0 5);
    Run.eq (T.duration_hash_fold_t 7 5) (T.date_hash_fold_t 7 5));
  Run.register "time: gen ranges" (fun () ->
    let st = Random.State.make [| 7 |] in
    let i_hi = T.days_from_civil 2100 1 1 * 86_400_000_000 in
    let d_lo = T.days_from_civil 1900 1 1 and d_hi = T.days_from_civil 2100 12 31 in
    let month = 30 * 86_400_000_000 in
    let seen_neg = ref false in
    for _ = 1 to 2000 do
      let i = QCheck2.Gen.generate1 ~rand:st T.instant_gen_t in
      if i < 0 || i >= i_hi then failwith ("instant_gen_t out of range: " ^ string_of_int i);
      let d = QCheck2.Gen.generate1 ~rand:st T.duration_gen_t in
      if d < -month || d > month then failwith ("duration_gen_t out of range: " ^ string_of_int d);
      if d < 0 then seen_neg := true;
      let x = QCheck2.Gen.generate1 ~rand:st T.date_gen_t in
      if x < d_lo || x > d_hi then failwith ("date_gen_t out of range: " ^ string_of_int x)
    done;
    Run.eq !seen_neg true)

(* zones — TZif v1–v4, the POSIX TZ footer, offset lookup, zoned views and wall-time resolution.
   Host-file tests print "tzdata: missing" and return when /usr/share/zoneinfo/<name> is absent. *)
let zoneinfo name =
  let p = "/usr/share/zoneinfo/" ^ name in
  if Sys.file_exists p then Some (In_channel.with_open_bin p In_channel.input_all)
  else (
    print_endline "tzdata: missing";
    None)

let host name k = match zoneinfo name with None -> () | Some b -> k b (Option.get (T.tz_of_tzif name b))
let at s = match T.instant_parse s with Some i -> i | None -> failwith ("bad instant " ^ s)
let ymd y m d = Option.get (T.date_of_ymd y m d)
let posix s = match T.tz_of_posix s with Some z -> z | None -> failwith ("posix refused: " ^ s)

let show_res = function
  | None -> "None"
  | Some (T.Exact i) -> "Exact " ^ T.instant_to_string i
  | Some (T.Fold (a, b)) -> "Fold (" ^ T.instant_to_string a ^ ", " ^ T.instant_to_string b ^ ")"
  | Some (T.Gap i) -> "Gap " ^ T.instant_to_string i

let show_days l = "[" ^ String.concat "; " (List.map (fun (d, n) -> T.date_to_string d ^ " " ^ T.duration_to_string n) l) ^ "]"
let off = Run.eq ~show:string_of_int

(* a TZif file from its parts: [times] in seconds, [types] (utoff, isdst, desigidx), the designations *)
let tzif ~version ~ts times idx types chars footer =
  let b = Buffer.create 256 in
  let header () =
    Buffer.add_string b "TZif";
    Buffer.add_char b version;
    Buffer.add_string b (String.make 15 '\000');
    List.iter (fun n -> Buffer.add_int32_be b (Int32.of_int n)) [ 0; 0; 0; List.length times; List.length types; String.length chars ]
  in
  let block ts =
    List.iter (fun t -> if ts = 8 then Buffer.add_int64_be b (Int64.of_int t) else Buffer.add_int32_be b (Int32.of_int t)) times;
    List.iter (fun i -> Buffer.add_char b (Char.chr i)) idx;
    List.iter
      (fun (u, d, c) ->
        Buffer.add_int32_be b (Int32.of_int u);
        Buffer.add_char b (Char.chr d);
        Buffer.add_char b (Char.chr c))
      types;
    Buffer.add_string b chars
  in
  header ();
  block 4;
  if version <> '\000' && ts = 8 then (
    header ();
    block 8;
    Buffer.add_string b ("\n" ^ footer ^ "\n"));
  Buffer.contents b

let zones () =
  Run.register "time: tzif_transitions" (fun () ->
    host "America/New_York" (fun _ z ->
      Run.eq ~show:Fun.id (T.tz_name z) "America/New_York";
      let a = at "2026-03-08T07:00:00Z" and b = at "2026-11-01T06:00:00Z" in
      off (T.tz_offset_at z (a - 1)) (-18000);
      off (T.tz_offset_at z a) (-14400);
      off (T.tz_offset_at z (b - 1)) (-14400);
      off (T.tz_offset_at z b) (-18000);
      off (T.tz_offset_at z (at "2026-01-15T12:00:00Z")) (-18000));
    host "Europe/Paris" (fun _ z ->
      let a = at "2026-03-29T01:00:00Z" and b = at "2026-10-25T01:00:00Z" in
      off (T.tz_offset_at z (a - 1)) 3600;
      off (T.tz_offset_at z a) 7200;
      off (T.tz_offset_at z (b - 1)) 7200;
      off (T.tz_offset_at z b) 3600);
    host "Asia/Tokyo" (fun _ z ->
      let d0 = ymd 2026 1 1 in
      for k = 0 to 364 do
        off (T.tz_offset_at z (((d0 + k) * 86_400_000_000) + 43_200_000_000)) 32400
      done);
    host "UTC" (fun _ z ->
      off (T.tz_offset_at z 0) 0;
      off (T.tz_offset_at z (at "2026-07-01T00:00:00Z")) 0;
      off (T.tz_offset_at z (at "2100-07-01T00:00:00Z")) 0));
  Run.register "time: tzif_footer_agrees" (fun () ->
    let agrees z rule lo hi =
      let p = posix rule in
      let n = ref 0 in
      Array.iter
        (fun t ->
          let y = T.date_year (T.fdiv t 86_400_000_000) in
          if y >= lo && y <= hi then (
            incr n;
            List.iter
              (fun dt ->
                let u = t + dt in
                if T.tz_offset_at z u <> T.tz_offset_at p u then
                  failwith (Printf.sprintf "%s at %s: table %d, rule %d" rule (T.instant_to_string u) (T.tz_offset_at z u) (T.tz_offset_at p u)))
              [ -1_000_000; 0; 1_000_000 ]))
        z.T.trans;
      (* a fat file lists two transitions a year to 2037; a slim one stops early and the rule covers the rest *)
      let last = z.T.trans.(Array.length z.T.trans - 1) in
      if T.date_year (T.fdiv last 86_400_000_000) >= hi then Run.eq ~show:string_of_int !n (2 * (hi - lo + 1))
      else if !n < 2 then failwith (rule ^ ": no table transitions in range");
      (* every year of the range, in the middle of January and July, agrees too *)
      for y = lo to hi do
        List.iter
          (fun m ->
            let u = ymd y m 15 * 86_400_000_000 in
            if T.tz_offset_at z u <> T.tz_offset_at p u then failwith (Printf.sprintf "%s: %d-%02d-15 differs" rule y m))
          [ 1; 7 ]
      done
    in
    host "America/New_York" (fun _ z ->
      agrees z "EST5EDT,M3.2.0,M11.1.0" 2007 2037;
      Run.eq (z.T.rule = (posix "EST5EDT,M3.2.0,M11.1.0").T.rule) true);
    host "Europe/Paris" (fun _ z ->
      agrees z "CET-1CEST,M3.5.0,M10.5.0/3" 1997 2037;
      Run.eq (z.T.rule = (posix "CET-1CEST,M3.5.0,M10.5.0/3").T.rule) true));
  Run.register "time: footer_past_2037" (fun () ->
    (* New York 2040-11-04T01:30, past the table, comes from the footer *)
    host "America/New_York" (fun _ z ->
      let n = Array.length z.T.trans in
      if n > 0 && z.T.trans.(n - 1) >= at "2040-01-01T00:00:00Z" then failwith "table reaches 2040";
      Run.eq ~show:show_res (T.datetime_of_civil z (ymd 2040 11 4) 1 30 0)
        (Some (T.Fold (at "2040-11-04T05:30:00Z", at "2040-11-04T06:30:00Z")));
      Run.eq ~show:show_res (T.datetime_of_civil z (ymd 2040 3 11) 2 30 0) (Some (T.Gap (at "2040-03-11T07:30:00Z")));
      off (T.tz_offset_at z (at "2040-07-01T00:00:00Z")) (-14400);
      off (T.tz_offset_at z (at "2099-12-01T00:00:00Z")) (-18000)));
  Run.register "time: tzif_garbage" (fun () ->
    let none s = Run.eq (T.tz_of_tzif "x" s = None) true in
    none "";
    none "TZif";
    none "TZif2";
    none (String.make 44 '\000');
    host "America/New_York" (fun b _ ->
      let n = String.length b in
      none (String.sub b 0 (n / 2));
      none (String.sub b 0 (n - 1));
      none (String.sub b 0 44);
      none ("TZiF" ^ String.sub b 4 (n - 4));
      none (String.sub b 0 4 ^ "9" ^ String.sub b 5 (n - 5));
      (* a footer that is not a POSIX rule *)
      none (String.sub b 0 (n - 1 - String.length "EST5EDT,M3.2.0,M11.1.0") ^ "EST5EDT,M3.2.0,M13.1.0\n")));
  Run.register "time: tzif_synthetic" (fun () ->
    (* v1-only (32-bit data, no footer); v2 64-bit with an empty footer; descending times and a bad index refused *)
    let types = [ (-18000, 0, 0); (-14400, 1, 4) ] and chars = "EST\000EDT\000" in
    let v1 = tzif ~version:'\000' ~ts:4 [ 1_000_000; 2_000_000 ] [ 1; 0 ] types chars "" in
    let z = Option.get (T.tz_of_tzif "v1" v1) in
    off (T.tz_offset_at z 0) (-18000);
    off (T.tz_offset_at z 1_000_000_000_000) (-14400);
    off (T.tz_offset_at z 3_000_000_000_000) (-18000);
    Run.eq (z.T.rule = None) true;
    let v2 = tzif ~version:'2' ~ts:8 [ -10_000_000_000; 1_000_000; 2_000_000 ] [ 0; 1; 0 ] types chars "" in
    let z2 = Option.get (T.tz_of_tzif "v2" v2) in
    Run.eq ~show:string_of_int z2.T.trans.(0) (-10_000_000_000_000_000);
    off (T.tz_offset_at z2 1_500_000_000_000) (-14400);
    off (T.tz_offset_at z2 5_000_000_000_000) (-18000);
    let v4 = tzif ~version:'4' ~ts:8 [ 1_000_000 ] [ 1 ] types chars "EST5EDT,M3.2.0,M11.1.0" in
    let z4 = Option.get (T.tz_of_tzif "v4" v4) in
    off (T.tz_offset_at z4 (at "2026-07-01T00:00:00Z")) (-14400);
    let none s = Run.eq (T.tz_of_tzif "x" s = None) true in
    none (tzif ~version:'\000' ~ts:4 [ 2_000_000; 1_000_000 ] [ 1; 0 ] types chars "");
    none (tzif ~version:'\000' ~ts:4 [ 1_000_000 ] [ 2 ] types chars "");
    none (tzif ~version:'\000' ~ts:4 [] [] [] chars "");
    none (v1 ^ "x"));
  Run.register "time: posix_grammar" (fun () ->
    let p = posix "<+0330>-3:30" in
    Run.eq ~show:Fun.id (T.tz_name p) "<+0330>-3:30";
    off (T.tz_offset_at p 0) 12600;
    Run.eq (Option.map (fun r -> (r.T.std_name, r.T.std_off, r.T.dst = None)) p.T.rule) (Some ("+0330", 12600, true));
    off (T.tz_offset_at (posix "JST-9") 0) 32400;
    let ny = posix "EST5EDT,M3.2.0,M11.1.0" in
    off (T.tz_offset_at ny (at "2026-03-08T06:59:59Z")) (-18000);
    off (T.tz_offset_at ny (at "2026-03-08T07:00:00Z")) (-14400);
    off (T.tz_offset_at ny (at "2026-11-01T05:59:59Z")) (-14400);
    off (T.tz_offset_at ny (at "2026-11-01T06:00:00Z")) (-18000);
    (* southern hemisphere: DST from the first Sunday of October to the third Sunday of February *)
    let sh = posix "<-03>3<-02>,M10.1.0/0,M2.3.0/0" in
    off (T.tz_offset_at sh (at "2026-07-01T00:00:00Z")) (-10800);
    off (T.tz_offset_at sh (at "2026-12-25T00:00:00Z")) (-7200);
    off (T.tz_offset_at sh (at "2027-01-25T00:00:00Z")) (-7200);
    off (T.tz_offset_at sh (at "2027-02-21T01:59:59Z")) (-7200);
    off (T.tz_offset_at sh (at "2027-02-21T02:00:00Z")) (-10800);
    (* Jn skips Feb 29 (J60 is always Mar 1), n counts it; a negative rule time *)
    let x = posix "XXX5YYY,J60,300/-1" in
    (match x.T.rule with
    | Some { T.dst = Some d; _ } ->
        off d.T.dst_off (-14400);
        Run.eq (d.T.start, d.T.start_at, d.T.stop, d.T.stop_at) (T.Jul 60, 7200, T.Yday 300, -3600)
    | _ -> failwith "XXX5YYY: no dst");
    off (T.tz_offset_at x (at "2024-03-01T06:59:59Z")) (-18000);
    off (T.tz_offset_at x (at "2024-03-01T07:00:00Z")) (-14400);
    (* 2024 is a leap year: day 300 is Oct 27; -1:00 local DST is 2024-10-26T23:00-04:00 = 2024-10-27T03:00Z *)
    off (T.tz_offset_at x (at "2024-10-27T02:59:59Z")) (-14400);
    off (T.tz_offset_at x (at "2024-10-27T03:00:00Z")) (-18000);
    (* M m.5.d is the last such weekday; /hh:mm:ss times; explicit dst offset *)
    let cet = posix "CET-1CEST-2,M3.5.0/2:00:00,M10.5.0/3" in
    off (T.tz_offset_at cet (at "2026-03-29T00:59:59Z")) 3600;
    off (T.tz_offset_at cet (at "2026-03-29T01:00:00Z")) 7200;
    List.iter
      (fun s -> if T.tz_of_posix s <> None then failwith ("accepted " ^ s))
      [ "EST"; "EST5EDT,M13.1.0,M11.1.0"; "EST5EDT,M3.2.0/168,M11.1.0"; ""; "ES5"; "EST5EDT"; "EST5EDT,M3.2.0"; "EST25";
        "EST5EDT,M3.6.0,M11.1.0"; "EST5EDT,M3.2.7,M11.1.0"; "EST5EDT,J0,M11.1.0"; "EST5EDT,366,M11.1.0"; "<AB>5";
        "EST5:3"; "EST5EDT,M3.2.0,M11.1.0x"; "EST5 "; "<EST5" ];
    Run.eq (T.tz_of_posix "EST5EDT,M3.2.0/-167,M11.1.0/167" <> None) true);
  Run.register "time: posix_offset_oracle" (fun () ->
    (* the allocation-free rule lookup equals a direct implementation (edges of y-1, y, y+1,
       stable-sorted, the last at or before the instant), kept here as the oracle *)
    let oracle (r : T.posix) us =
      match r.T.dst with
      | None -> r.T.std_off
      | Some d ->
          let secs = T.fdiv us 1_000_000 in
          let y = T.date_year (T.fdiv (secs + r.T.std_off) 86400) in
          let day yy rd =
            match rd with
            | T.Mwd (m, w, wd) ->
                let first = T.days_from_civil yy m 1 in
                let x = first + T.fmod (wd - T.fmod (T.iso_weekday_of_days first) 7) 7 + (7 * (w - 1)) in
                if x >= first + T.date_days_in_month yy m then x - 7 else x
            | T.Jul j -> T.days_from_civil yy 1 1 + j - 1 + if j >= 60 && T.date_leap_year yy then 1 else 0
            | T.Yday k -> T.days_from_civil yy 1 1 + k
          in
          let edges yy =
            [ ((day yy d.T.start * 86400) + d.T.start_at - r.T.std_off, d.T.dst_off);
              ((day yy d.T.stop * 86400) + d.T.stop_at - d.T.dst_off, r.T.std_off) ]
          in
          let all = List.stable_sort (fun (a, _) (b, _) -> compare a b) (edges (y - 1) @ edges y @ edges (y + 1)) in
          List.fold_left (fun o (t, o') -> if t <= secs then o' else o) r.T.std_off all
    in
    List.iter
      (fun rule ->
        let z = posix rule in
        let r = Option.get z.T.rule in
        let lo = at "2023-12-20T00:00:00Z" in
        (* every 7 min 13 s over ~2.2 years, plus every second around each new year *)
        let k = ref lo in
        while !k < at "2026-03-01T00:00:00Z" do
          if T.tz_offset_at z !k <> oracle r !k then failwith (Printf.sprintf "%s at %s" rule (T.instant_to_string !k));
          k := !k + 433_000_000
        done;
        List.iter
          (fun y ->
            let c = ymd y 1 1 * 86_400_000_000 in
            for s = -100_000 to 100_000 do
              if s mod 7 = 0 then
                let u = c + (s * 1_000_000) in
                if T.tz_offset_at z u <> oracle r u then failwith (Printf.sprintf "%s at %s" rule (T.instant_to_string u))
            done)
          [ 1965; 1970; 2024; 2025; 2026 ])
      [ "EST5EDT,M3.2.0,M11.1.0"; "<-03>3<-02>,M10.1.0/0,M2.3.0/0"; "EST5EDT,0/0,J365/25"; "XXX5YYY,J60,300/-1";
        "CET-1CEST,M3.5.0,M10.5.0/3"; "<+13>-13<+14>,M9.5.0/3,M4.1.0/4"; "AAA-14BBB,J1/-167,J365/167"; "JST-9" ];
    (* permanent DST: EDT the whole year, across the new year *)
    let p = posix "EST5EDT,0/0,J365/25" in
    List.iter
      (fun s -> off (T.tz_offset_at p (at s)) (-14400))
      [ "2026-01-01T04:59:59Z"; "2026-01-01T05:00:00Z"; "2026-01-01T03:59:59Z"; "2026-07-01T00:00:00Z"; "2025-12-31T23:00:00Z";
        "2024-12-31T04:00:00Z"; "2028-12-31T12:00:00Z" ]);
  Run.register "time: fixed_bounds" (fun () ->
    let name s = Option.map T.tz_name (T.tz_fixed s) in
    Run.eq (name 86340) (Some "+23:59");
    Run.eq (name 86400) None;
    Run.eq (name 86341) None;
    Run.eq (name (-86340)) (Some "-23:59");
    Run.eq (name (-86341)) None;
    Run.eq (name (-19800)) (Some "-05:30");
    Run.eq (name 19800) (Some "+05:30");
    Run.eq (name 0) (Some "+00:00");
    off (T.tz_offset_at (Option.get (T.tz_fixed (-19800))) (at "2026-07-01T00:00:00Z")) (-19800);
    Run.eq ~show:Fun.id (T.tz_name T.tz_utc_zone) "UTC";
    off (T.tz_offset_at T.tz_utc_zone 0) 0);
  Run.register "time: resolve_pst" (fun () ->
    let z = posix "PST8PDT,M3.2.0,M11.1.0" in
    let r = Run.eq ~show:show_res in
    let i = at "2026-12-01T03:00:00Z" in
    r (T.datetime_of_civil z (ymd 2026 11 30) 19 0 0) (Some (T.Exact i));
    Run.eq ~show:Fun.id (T.datetime_to_basic (T.datetime_in_utc i)) "20261201T030000Z";
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone z i)) "2026-11-30T19:00:00-08:00";
    let g = at "2026-03-08T10:30:00Z" in
    r (T.datetime_of_civil z (ymd 2026 3 8) 2 30 0) (Some (T.Gap g));
    let v = T.datetime_in_zone z g in
    Run.eq (T.datetime_hour v, T.datetime_minute v) (3, 30);
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 v) "2026-03-08T03:30:00-07:00";
    let a = at "2026-11-01T08:30:00Z" and b = at "2026-11-01T09:30:00Z" in
    r (T.datetime_of_civil z (ymd 2026 11 1) 1 30 0) (Some (T.Fold (a, b)));
    Run.eq ~show:T.instant_to_string (T.datetime_earliest (T.Exact i)) i;
    Run.eq ~show:T.instant_to_string (T.datetime_earliest (T.Gap g)) g;
    Run.eq ~show:T.instant_to_string (T.datetime_earliest (T.Fold (a, b))) a;
    r (T.datetime_of_civil z (ymd 2026 11 30) 24 0 0) None;
    r (T.datetime_of_civil z (ymd 2026 11 30) 23 60 0) None;
    r (T.datetime_of_civil z (ymd 2026 11 30) 23 0 60) None;
    r (T.datetime_of_civil z (ymd 2026 11 30) (-1) 0 0) None;
    (* the edges of the gap and the fold *)
    r (T.datetime_of_civil z (ymd 2026 3 8) 1 59 59) (Some (T.Exact (at "2026-03-08T09:59:59Z")));
    r (T.datetime_of_civil z (ymd 2026 3 8) 3 0 0) (Some (T.Exact (at "2026-03-08T10:00:00Z")));
    r (T.datetime_of_civil z (ymd 2026 3 8) 2 0 0) (Some (T.Gap (at "2026-03-08T10:00:00Z")));
    r (T.datetime_of_civil z (ymd 2026 11 1) 0 59 59) (Some (T.Exact (at "2026-11-01T07:59:59Z")));
    r (T.datetime_of_civil z (ymd 2026 11 1) 1 0 0) (Some (T.Fold (at "2026-11-01T08:00:00Z", at "2026-11-01T09:00:00Z")));
    r (T.datetime_of_civil z (ymd 2026 11 1) 2 0 0) (Some (T.Exact (at "2026-11-01T10:00:00Z")));
    (* UTC and a fixed zone never gap or fold *)
    r (T.datetime_of_civil T.tz_utc_zone (ymd 2026 3 8) 2 30 0) (Some (T.Exact (at "2026-03-08T02:30:00Z"))));
  Run.register "time: views" (fun () ->
    let z = posix "PST8PDT,M3.2.0,M11.1.0" in
    let i = at "2026-12-01T03:00:00.250Z" in
    let v = T.datetime_in_zone z i in
    Run.eq ~show:string_of_int (T.datetime_instant v) i;
    Run.eq (T.datetime_year v, T.datetime_month v, T.datetime_day v) (2026, 11, 30);
    Run.eq (T.datetime_hour v, T.datetime_minute v, T.datetime_second v, T.datetime_micro v) (19, 0, 0, 250_000);
    Run.eq (T.datetime_date v) (ymd 2026 11 30);
    Run.eq (T.datetime_weekday v) T.Mon;
    Run.eq ~show:T.duration_to_string (T.datetime_offset v) (T.duration_of_hours (-8));
    Run.eq ~show:Fun.id (T.datetime_zone_name v) "PST8PDT,M3.2.0,M11.1.0";
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 v) "2026-11-30T19:00:00.250-08:00";
    (* negative instants floor *)
    let u = T.datetime_in_utc (-1) in
    Run.eq (T.datetime_year u, T.datetime_month u, T.datetime_day u, T.datetime_hour u, T.datetime_second u, T.datetime_micro u)
      (1969, 12, 31, 23, 59, 999_999);
    let la = { z with T.name = "America/Los_Angeles" } in
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.datetime_pp_t (T.datetime_in_zone la (at "2026-12-01T03:00:00Z")))
      "2026-11-30T19:00:00-08:00[America/Los_Angeles]";
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.datetime_pp_t (T.datetime_in_utc (at "2026-12-01T03:00:00Z"))) "2026-12-01T03:00:00Z[UTC]";
    Run.eq ~show:Fun.id (Format.asprintf "%a" T.tz_pp_t la) "America/Los_Angeles";
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone (Option.get (T.tz_fixed 19800)) 0)) "1970-01-01T05:30:00+05:30";
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone (Option.get (T.tz_fixed 0)) 0)) "1970-01-01T00:00:00+00:00";
    (* eq / compare / hash: the instant, then the zone name *)
    let w = T.datetime_in_zone la (at "2026-12-01T03:00:00Z") and w' = T.datetime_in_utc (at "2026-12-01T03:00:00Z") in
    Run.eq (T.datetime_equal_t w w) true;
    Run.eq (T.datetime_equal_t w w') false;
    Run.eq (T.datetime_compare_t w w' < 0) true;
    Run.eq (T.datetime_compare_t (T.datetime_in_utc 1) w < 0) true;
    Run.eq (T.datetime_compare_t w (T.datetime_in_zone la (at "2026-12-01T03:00:00Z"))) 0;
    Run.eq (T.datetime_hash_fold_t 0 w = T.datetime_hash_fold_t 0 (T.datetime_in_zone la (at "2026-12-01T03:00:00Z"))) true;
    Run.eq (T.datetime_hash_fold_t 0 w = T.datetime_hash_fold_t 0 w') false;
    Run.eq ~show:Fun.id (T.datetime_to_basic (T.datetime_in_utc (at "2026-12-01T03:00:00.999Z"))) "20261201T030000Z");
  Run.register "time: local_input" (fun () ->
    let z = posix "PST8PDT,M3.2.0,M11.1.0" in
    let i = at "2026-12-01T03:00:00Z" in
    Run.eq ~show:show_res (T.datetime_of_local_input z "2026-11-30T19:00") (Some (T.Exact i));
    Run.eq ~show:Fun.id (T.datetime_to_local_input (T.datetime_in_zone z i)) "2026-11-30T19:00";
    Run.eq ~show:show_res (T.datetime_of_local_input z "2026-11-30T19:00:00") (Some (T.Exact i));
    Run.eq ~show:show_res (T.datetime_of_local_input z "2026-11-30T19:00:05") (Some (T.Exact (i + 5_000_000)));
    Run.eq ~show:Fun.id (T.datetime_to_local_input (T.datetime_in_zone z (i + 5_000_000))) "2026-11-30T19:00:05";
    Run.eq ~show:Fun.id (T.datetime_to_local_input (T.datetime_in_zone z (i + 500_000))) "2026-11-30T19:00";
    Run.eq ~show:show_res (T.datetime_of_local_input z "2026-03-08T02:30") (Some (T.Gap (at "2026-03-08T10:30:00Z")));
    List.iter
      (fun s -> if T.datetime_of_local_input z s <> None then failwith ("accepted " ^ s))
      [ "2026-11-30T19:00:5"; "2026-11-30 19:00"; "2026-11-30t19:00"; "2026-11-30T24:00"; "2026-11-30T19:60";
        "2026-02-30T10:00"; "2026-11-30T19:00:60"; "2026-11-30T19:00Z"; "2026-11-30T19:00:00.5"; "2026-11-30T19"; "";
        " 2026-11-30T19:00"; "2026-11-30T19-00" ]);
  Run.register "time: a local input shown in a zone reads back as the same instant" (fun () ->
    (* an edit form shows a stored instant in the user's zone and reads it back as the same instant *)
    let z = posix "PST8PDT,M3.2.0,M11.1.0" in
    let i = at "2026-11-15T03:00:00Z" in
    let shown = T.datetime_to_local_input (T.datetime_in_zone z i) in
    Run.eq ~show:Fun.id shown "2026-11-14T19:00";
    Run.eq ~show:show_res (T.datetime_of_local_input z shown) (Some (T.Exact i)));
  Run.register "time: split_days" (fun () ->
    let z = posix "PST8PDT,M3.2.0,M11.1.0" in
    let d = ymd 2026 11 30 in
    let s = Run.eq ~show:show_days in
    let from = T.datetime_earliest (Option.get (T.datetime_of_civil z d 23 50 0)) in
    s (T.datetime_split_days z from (from + T.duration_of_minutes 30))
      [ (d, T.duration_of_minutes 10); (d + 1, T.duration_of_minutes 20) ];
    s (T.datetime_split_days z from from) [];
    s (T.datetime_split_days z (from + 1) from) [];
    let ny = posix "EST5EDT,M3.2.0,M11.1.0" in
    let day z d = T.datetime_split_days z (T.datetime_start_of_day z d) (T.datetime_start_of_day z (d + 1)) in
    s (day ny (ymd 2026 3 8)) [ (ymd 2026 3 8, T.duration_of_hours 23) ];
    s (day ny (ymd 2026 11 1)) [ (ymd 2026 11 1, T.duration_of_hours 25) ];
    s (day ny (ymd 2026 7 1)) [ (ymd 2026 7 1, T.duration_of_hours 24) ];
    host "America/New_York" (fun _ z ->
      s (day z (ymd 2026 3 8)) [ (ymd 2026 3 8, T.duration_of_hours 23) ];
      s (day z (ymd 2026 11 1)) [ (ymd 2026 11 1, T.duration_of_hours 25) ]);
    (* three days across the spring gap *)
    s (T.datetime_split_days ny (T.datetime_start_of_day ny (ymd 2026 3 7)) (T.datetime_start_of_day ny (ymd 2026 3 10)))
      [ (ymd 2026 3 7, T.duration_of_hours 24); (ymd 2026 3 8, T.duration_of_hours 23); (ymd 2026 3 9, T.duration_of_hours 24) ];
    (* a year of days sums to the span *)
    let a = T.datetime_start_of_day ny (ymd 2026 1 1) and b = T.datetime_start_of_day ny (ymd 2027 1 1) in
    let l = T.datetime_split_days ny a b in
    Run.eq ~show:string_of_int (List.length l) 365;
    Run.eq ~show:string_of_int (List.fold_left (fun acc (_, n) -> acc + n) 0 l) (b - a));
  Run.register "time: midnight_gap" (fun () ->
    (* midnight is in the gap, so the day starts at 01:00 -02:00 *)
    let z = posix "<-03>3<-02>,M10.1.0/0,M2.3.0/0" in
    let d = ymd 2026 10 4 in
    Run.eq ~show:T.instant_to_string (T.datetime_start_of_day z d) (at "2026-10-04T03:00:00Z");
    Run.eq ~show:show_res (T.datetime_of_civil z d 0 0 0) (Some (T.Gap (at "2026-10-04T03:00:00Z")));
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone z (T.datetime_start_of_day z d))) "2026-10-04T01:00:00-02:00";
    Run.eq ~show:show_days
      (T.datetime_split_days z (T.datetime_start_of_day z d) (T.datetime_start_of_day z (d + 1)))
      [ (d, T.duration_of_hours 23) ];
    (* the fall-back end at midnight: 23:00-23:59 on 2027-02-20 occurs twice; 2027-02-21 starts at 00:00 -03:00 *)
    Run.eq ~show:T.instant_to_string (T.datetime_start_of_day z (ymd 2027 2 21)) (at "2027-02-21T03:00:00Z");
    Run.eq ~show:show_res (T.datetime_of_civil z (ymd 2027 2 20) 23 30 0)
      (Some (T.Fold (at "2027-02-21T01:30:00Z", at "2027-02-21T02:30:00Z")));
    Run.eq ~show:show_days
      (T.datetime_split_days z (T.datetime_start_of_day z (ymd 2027 2 20)) (T.datetime_start_of_day z (ymd 2027 2 21)))
      [ (ymd 2027 2 20, T.duration_of_hours 25) ]);
  Run.register "time: midnight_straddle" (fun () ->
    (* a transition that straddles local midnight (Moncton, Goose Bay and St Johns 1987-2011
       fell back at 00:01 to 23:01; Toronto 1919 jumped from 23:30 to 00:30). start_of_day is the first instant
       whose local date is d, and split_days cuts at every change of Datetime.date, by a minute scan *)
    let day = 86_400_000_000 and minute = 60_000_000 in
    let date z t = T.datetime_date (T.datetime_in_zone z t) in
    let checked = ref 0 in
    let scan z t0 =
      let lo = t0 - (2 * day) and hi = t0 + (2 * day) in
      (* the brute force: the first minute of each date in [lo, hi) and the runs of equal dates *)
      let first = Hashtbl.create 8 and runs = ref [] in
      let t = ref lo in
      while !t < hi do
        let d = date z !t in
        if not (Hashtbl.mem first d) then Hashtbl.add first d !t;
        (match !runs with (d', n) :: rest when d' = d -> runs := (d, n + minute) :: rest | l -> runs := (d, minute) :: l);
        t := !t + minute
      done;
      let runs = List.rev !runs in
      let name = T.tz_name z ^ " " ^ T.instant_to_string t0 in
      (* a date first seen after lo (the date of lo began before the window) *)
      Hashtbl.iter
        (fun d f ->
          if f > lo then
            Run.eq ~show:(fun i -> name ^ " " ^ T.date_to_string d ^ " " ^ T.instant_to_string i) (T.datetime_start_of_day z d) f)
        first;
      Run.eq ~show:(fun l -> name ^ " " ^ show_days l) (T.datetime_split_days z lo hi) runs;
      incr checked
    in
    let straddles z =
      let n = Array.length z.T.trans in
      for k = 0 to n - 1 do
        let t = z.T.trans.(k) in
        let before = if k = 0 then z.T.offsets.(0) else z.T.offsets.(z.T.idx.(k - 1)) and after = z.T.offsets.(z.T.idx.(k)) in
        let wb = T.fdiv ((t - 1) + (before * 1_000_000)) day and wa = T.fdiv (t + (after * 1_000_000)) day in
        if wb <> wa && t > at "1900-01-01T00:00:00Z" && before mod 60 = 0 && after mod 60 = 0 then scan z t
      done
    in
    List.iter (fun name -> host name (fun _ z -> straddles z)) [ "America/Moncton"; "America/Goose_Bay"; "America/St_Johns"; "America/Toronto" ];
    if !checked > 0 && !checked < 60 then failwith (Printf.sprintf "only %d straddling transitions" !checked);
    (* the vectors: Moncton 2003-10-26 books 1 h 59 to the 25th and 1 h 01 to the 26th *)
    host "America/Moncton" (fun _ z ->
      Run.eq ~show:show_days
        (T.datetime_split_days z (at "2003-10-26T02:00:00Z") (at "2003-10-26T05:00:00Z"))
        [ (ymd 2003 10 25, T.duration_of_hours 1); (ymd 2003 10 26, T.duration_of_minutes 1);
          (ymd 2003 10 25, T.duration_of_minutes 59); (ymd 2003 10 26, T.duration_of_hours 1) ];
      Run.eq ~show:T.instant_to_string (T.datetime_start_of_day z (ymd 2003 10 26)) (at "2003-10-26T03:00:00Z"));
    (* Toronto 1919-03-31: 23:30 EST jumped to 00:30 EDT, so the 31st begins at the transition *)
    host "America/Toronto" (fun _ z ->
      let s = T.datetime_start_of_day z (ymd 1919 3 31) in
      Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone z s)) "1919-03-31T00:30:00-04:00");
    (* synthetic: a rule whose spring jump crosses midnight, 23:30 -> 00:30 *)
    let z = posix "<-03>3<-02>,M10.1.0/23:30,M2.3.0/0" in
    let s = T.datetime_start_of_day z (ymd 2026 10 5) in
    Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone z s)) "2026-10-05T00:30:00-02:00";
    scan z s);
  Run.register "time: utc_prints_z" (fun () ->
    List.iter
      (fun i ->
        let s = T.datetime_to_rfc3339 (T.datetime_in_utc i) in
        if not (String.ends_with ~suffix:"Z" s) then failwith s;
        Run.eq ~show:Fun.id s (T.instant_to_string i);
        Run.eq ~show:Fun.id (T.datetime_to_rfc3339 (T.datetime_in_zone T.tz_utc_zone i)) s)
      [ 0; -1; at "2026-12-01T03:00:00Z"; at "2026-12-01T03:00:00.120Z"; at "2026-12-01T03:00:00.123456Z" ])

let init () =
  core ();
  zones ()

(* within? on the wide microseconds, never through Duration.to-ms *)
let () =
  Run.register "time: within? is computed on the wide microseconds, past Duration.to-ms's 32-bit range" (fun () ->
    let days n = T.duration_of_days n in
    let a = T.instant_of_unix_seconds 0 in
    let b = T.instant_add a (days 100) in
    Run.eq (T.instant_within a b (days 100)) true;
    Run.eq (T.instant_within b a (days 100)) true;
    Run.eq (T.instant_within a b (T.duration_sub (days 100) 1)) false;
    Run.eq (T.instant_within a b (T.duration_neg (days 1))) false)
