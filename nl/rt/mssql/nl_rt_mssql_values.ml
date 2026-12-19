(* see nl_rt_mssql_values.mli *)
module S = Nl_rt.Sql
module Ty = Nl_rt_tds.Tds_types

let tds_type : S.sqltype -> (Ty.sqltype, string) result = function
  | S.Bit -> Ok Ty.Bit
  | S.Int S.I1 -> Ok (Ty.Int `I1)
  | S.Int S.I2 -> Ok (Ty.Int `I2)
  | S.Int S.I4 -> Ok (Ty.Int `I4)
  | S.Int S.I8 -> Ok (Ty.Int `I8)
  | S.Float S.F4 -> Ok (Ty.Float `F4)
  | S.Float S.F8 -> Ok (Ty.Float `F8)
  | S.Decimal (p, s) -> Ok (Ty.Decimal (p, s))
  | S.Nvarchar n -> Ok (Ty.Nvarchar n)
  | S.Varchar n -> Ok (Ty.Varchar n)
  | S.Guid -> Ok Ty.Guid
  | S.Date -> Ok Ty.Date
  | S.Datetime2 n -> Ok (Ty.Datetime2 n)
  | S.Datetimeoffset n -> Ok (Ty.Datetimeoffset n)
  | S.Varbinary n -> Ok (Ty.Varbinary n)
  | S.Unsupported name -> Error name

(* 03 §4.10: a message is at most 160 bytes; cut on a UTF-8 boundary *)
let clip s =
  if String.length s <= 160 then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back 157) ^ "..."

let digits s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s
let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let hexval c = if c <= '9' then Char.code c - 48 else (Char.code (Char.lowercase_ascii c) - 87)

let ( let* ) = Result.bind

(* an optional sign and decimal digits; [Int64.of_string] refuses an overflow *)
let int_text s =
  let neg = String.length s > 0 && s.[0] = '-' in
  let body = if neg then String.sub s 1 (String.length s - 1) else s in
  if not (digits body) then Error "not an integer" else
    match Int64.of_string_opt s with Some n -> Ok n | None -> Error "out of the 64-bit range"

let int_range = function
  | `I1 -> (0L, 255L)
  | `I2 -> (-32768L, 32767L)
  | `I4 -> (-2147483648L, 2147483647L)
  | `I8 -> (Int64.min_int, Int64.max_int)

let width_name = function `I1 -> "tinyint" | `I2 -> "smallint" | `I4 -> "int" | `I8 -> "bigint"

let strip_leading_zeros d =
  let n = String.length d in
  let rec go i = if i < n - 1 && d.[i] = '0' then go (i + 1) else i in
  if n = 0 then "0" else String.sub d (go 0) (n - go 0)

let strip_trailing_zeros f =
  let rec go n = if n > 0 && f.[n - 1] = '0' then go (n - 1) else n in
  String.sub f 0 (go (String.length f))

(* a fraction of at most [scale] digits once trailing zeros beyond it are dropped *)
let fit_fraction ~scale f =
  if String.length f <= scale then Ok f
  else
    let t = strip_trailing_zeros f in
    if String.length t <= scale then Ok (String.sub f 0 scale) else Error (Printf.sprintf "more than %d fraction digits" scale)

let decimal_text (p, s) text =
  let neg = String.length text > 0 && text.[0] = '-' in
  let body = if neg then String.sub text 1 (String.length text - 1) else text in
  let ip, fp = match String.index_opt body '.' with Some i -> (String.sub body 0 i, String.sub body (i + 1) (String.length body - i - 1)) | None -> (body, "") in
  if not (digits ip && (fp = "" || digits fp)) || (String.contains body '.' && fp = "") then Error "not a decimal"
  else
    let* fp = fit_fraction ~scale:s fp in
    let ip = strip_leading_zeros ip in
    let int_digits = if ip = "0" then 0 else String.length ip in
    if int_digits > p - s then Error (Printf.sprintf "%d integer digits exceed decimal(%d,%d)" int_digits p s)
    else
      let d = strip_leading_zeros (ip ^ fp) in
      Ok (Ty.Decimal { negative = neg && String.exists (fun c -> c <> '0') d; digits = d; scale = String.length fp })

let bit_text = function
  | "t" | "true" | "1" -> Ok true
  | "f" | "false" | "0" -> Ok false
  | _ -> Error "not a bit (t, f, true, false, 0, 1)"

(* 2.2.5.5.1.7: the first three groups are little-endian on the wire *)
let guid_text s =
  let groups = String.split_on_char '-' s in
  match groups with
  | [ a; b; c; d; e ]
    when String.length a = 8 && String.length b = 4 && String.length c = 4 && String.length d = 4 && String.length e = 12
         && String.for_all is_hex (String.concat "" groups) ->
      let bytes h = String.init (String.length h / 2) (fun i -> Char.chr ((hexval h.[2 * i] lsl 4) lor hexval h.[(2 * i) + 1])) in
      let rev x = String.init (String.length x) (fun i -> x.[String.length x - 1 - i]) in
      Ok (rev (bytes a) ^ rev (bytes b) ^ rev (bytes c) ^ bytes d ^ bytes e)
  | _ -> Error "not a guid XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX"

(* Howard Hinnant's days_from_civil, proleptic Gregorian, shifted so 0001-01-01 is day 0 (2.2.5.5.1.8) *)
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let doy = (((153 * (if m > 2 then m - 3 else m + 9)) + 2) / 5) + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let day0 = days_from_civil 1 1 1
let leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0
let month_days y m = match m with 2 -> if leap y then 29 else 28 | 4 | 6 | 9 | 11 -> 30 | _ -> 31

let num s i n = let x = String.sub s i n in if digits x then Some (int_of_string x) else None

let date_part s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then Error "not a date YYYY-MM-DD"
  else
    match (num s 0 4, num s 5 2, num s 8 2) with
    | Some y, Some m, Some d when y >= 1 && m >= 1 && m <= 12 && d >= 1 && d <= month_days y m -> Ok (days_from_civil y m d - day0)
    | _ -> Error "not a date YYYY-MM-DD in 0001..9999"

(* [YYYY-MM-DD HH:MM:SS[.f…]]: days, seconds of the day and the fraction digits; the rest of the text is returned *)
let datetime_part s =
  if String.length s < 19 || (s.[10] <> ' ' && s.[10] <> 'T') || s.[13] <> ':' || s.[16] <> ':' then Error "not a timestamp YYYY-MM-DD HH:MM:SS"
  else
    let* days = date_part (String.sub s 0 10) in
    match (num s 11 2, num s 14 2, num s 17 2) with
    | Some h, Some mi, Some sec when h < 24 && mi < 60 && sec < 60 ->
        let n = String.length s in
        let frac, rest =
          if n > 19 && s.[19] = '.' then
            let rec go i = if i < n && s.[i] >= '0' && s.[i] <= '9' then go (i + 1) else i in
            let e = go 20 in
            (String.sub s 20 (e - 20), String.sub s e (n - e))
          else ("", String.sub s 19 (n - 19))
        in
        if n > 19 && s.[19] = '.' && frac = "" then Error "empty fraction" else Ok (days, (h * 3600) + (mi * 60) + sec, frac, rest)
    | _ -> Error "not a timestamp YYYY-MM-DD HH:MM:SS"

let ticks_of ~scale secs frac =
  let* f = fit_fraction ~scale frac in
  let p = String.length f in
  let pow = let rec go k a = if k = 0 then a else go (k - 1) (Int64.mul a 10L) in go p 1L in
  Ok (Int64.add (Int64.mul (Int64.of_int secs) pow) (if f = "" then 0L else Int64.of_string f), p)

let offset_text = function
  | "Z" | "+00" | "+00:00" | "-00:00" -> Ok 0
  | o ->
      let n = String.length o in
      let sign = if n > 0 && o.[0] = '-' then -1 else 1 in
      if n = 0 || (o.[0] <> '+' && o.[0] <> '-') then Error "no offset (Z or +HH:MM)"
      else
        let hm = match n with 3 -> (num o 1 2, Some 0) | 6 when o.[3] = ':' -> (num o 1 2, num o 4 2) | _ -> (None, None) in
        match hm with
        | Some h, Some m when m < 60 && (h * 60) + m <= 840 -> Ok (sign * ((h * 60) + m))
        | _ -> Error "offset not +HH:MM within 14:00"

let hex_text s =
  let n = String.length s in
  let body = if n >= 2 && (String.sub s 0 2 = "0x" || String.sub s 0 2 = "\\x") then String.sub s 2 (n - 2) else s in
  if String.length body mod 2 <> 0 || not (String.for_all is_hex body) then Error "not hex"
  else Ok (String.init (String.length body / 2) (fun i -> Char.chr ((hexval body.[2 * i] lsl 4) lor hexval body.[(2 * i) + 1])))

let value_of (t : Ty.sqltype) text : (Ty.value, string) result =
  match t with
  | Ty.Bit -> Result.map (fun b -> Ty.Bool b) (bit_text text)
  | Ty.Int w ->
      let* n = int_text text in
      let lo, hi = int_range w in
      if n < lo || n > hi then Error (Printf.sprintf "%s out of the %s range" text (width_name w)) else Ok (Ty.Int n)
  | Ty.Float w -> (
      let ok_chars = String.for_all (fun c -> (c >= '0' && c <= '9') || String.contains "+-.eE" c) text in
      match if ok_chars then float_of_string_opt text else None with
      | Some x when Float.is_finite x && (w = `F8 || Float.abs x <= 3.4028234663852886e38) -> Ok (Ty.Float x)
      | Some _ -> Error "out of the float range"
      | None -> Error "not a finite float")
  | Ty.Decimal (p, s) -> decimal_text (p, s) text
  | Ty.Nvarchar _ -> if String.is_valid_utf_8 text then Ok (Ty.Text text) else Error "malformed UTF-8"
  | Ty.Varchar _ -> (
      (* a character outside the code page is a refusal, never a silent '?' *)
      match Ty.cp1252_of_utf8 text with Ok _ -> Ok (Ty.Text text) | Error m -> Error m)
  | Ty.Guid -> Result.map (fun g -> Ty.Guid g) (guid_text text)
  | Ty.Date -> Result.map (fun d -> Ty.Date d) (date_part text)
  | Ty.Datetime2 scale ->
      let* days, secs, frac, rest = datetime_part text in
      if rest <> "" then Error "a datetime2 has no offset"
      else
        let* ticks, vs = ticks_of ~scale secs frac in
        Ok (Ty.Datetime2 { days; ticks; scale = vs })
  | Ty.Datetimeoffset scale ->
      let* days, secs, frac, rest = datetime_part text in
      let* off = offset_text rest in
      (* the wire carries UTC (2.2.5.5.1.8): local wall time minus the offset *)
      let utc = (secs - (off * 60)) in
      let days = days + (if utc < 0 then -1 else if utc >= 86400 then 1 else 0) in
      let secs = ((utc mod 86400) + 86400) mod 86400 in
      let* ticks, vs = ticks_of ~scale secs frac in
      Ok (Ty.Datetimeoffset { days; ticks; scale = vs; offset_min = off })
  | Ty.Varbinary _ -> Result.map (fun b -> Ty.Bytes b) (hex_text text)
  | Ty.Unsupported n -> Error ("unsupported type " ^ n)

let encode (t : S.sqltype) (v : S.value) =
  let refuse why = Error (clip why) in
  match tds_type t with
  | Error n -> refuse ("unsupported type " ^ n)
  | Ok tt -> (
      let r = match v with None -> Ok Ty.Null | Some text -> value_of tt text in
      match r with
      | Error why -> refuse why
      | Ok tv -> (
          (* the writer's own range and size checks, run here so a refusal comes before anything is sent *)
          match Ty.write_value tt tv (Buffer.create 16) with
          | () -> Ok tv
          | exception (Invalid_argument m | Failure m) ->
              let m = if String.starts_with ~prefix:"tds: " m then String.sub m 5 (String.length m - 5) else m in
              refuse m))

let row names vals = Nl_rt.Sql.row_of_list (List.combine names vals)

let message s =
  let rec go n = if n > 0 && (s.[n - 1] = '.' || s.[n - 1] = ' ' || s.[n - 1] = '\n' || s.[n - 1] = '\r') then go (n - 1) else n in
  clip (String.sub s 0 (go (String.length s)))
