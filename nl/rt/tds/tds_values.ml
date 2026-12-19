(* raw value bytes -> canonical text; see the .mli for the per-type texts *)

exception Bad of string

let bad fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt

(* unsigned little-endian integer of [n] <= 7 bytes at [off] (2.2.5.5.1.1) *)
let le s off n =
  let r = ref 0 in
  for i = n - 1 downto 0 do r := (!r lsl 8) lor Char.code s.[off + i] done;
  !r

let le64 s off =
  let r = ref 0L in
  for i = 7 downto 0 do r := Int64.logor (Int64.shift_left !r 8) (Int64.of_int (Char.code s.[off + i])) done;
  !r

(* sign-extend an [n]-byte value *)
let signed n v = let top = 1 lsl ((8 * n) - 1) in if v land top <> 0 then v - (top lsl 1) else v

let want what n s = if String.length s <> n then bad "%s: length %d, expected %d" what (String.length s) n

(* the shortest %.Ng (N = 1..digits_max) whose parse satisfies [round_trips]; Postgres prints float4 / float8
   the same way (shortest round-trip text), and Sql.to_float_opt parses it *)
let shortest ~digits_max ~round_trips f =
  let rec go n =
    let s = Printf.sprintf "%.*g" n f in
    if n >= digits_max || round_trips (float_of_string s) then s else go (n + 1)
  in
  go 1

let f32 x = Int32.float_of_bits (Int32.bits_of_float x)

(* 2.2.5.5.1.5: IEEE 754 single (4 bytes, at most 9 significant digits) / double (8 bytes, at most 17);
   non-finite refused *)
let float_text s =
  let f, digits_max, round_trips =
    match String.length s with
    | 4 -> let f = Int32.float_of_bits (Int32.of_int (le s 0 4)) in (f, 9, fun y -> f32 y = f)
    | 8 -> let f = Int64.float_of_bits (le64 s 0) in (f, 17, fun y -> y = f)
    | n -> bad "float: length %d" n
  in
  match Float.classify_float f with
  | FP_nan | FP_infinite -> bad "non-finite float"
  | _ -> shortest ~digits_max ~round_trips f

(* LE magnitude bytes -> decimal digits, exactly: little-endian base-10 digit array, acc = acc * 256 + byte from
   the most significant byte down (16 bytes < 10^39) *)
let digits_of_le s off n =
  let d = Array.make 40 0 in
  for i = off + n - 1 downto off do
    let carry = ref (Char.code s.[i]) in
    for j = 0 to 39 do
      let v = (d.(j) * 256) + !carry in
      d.(j) <- v mod 10;
      carry := v / 10
    done
  done;
  let top = ref 39 in
  while !top > 0 && d.(!top) = 0 do decr top done;
  String.init (!top + 1) (fun i -> Char.chr (48 + d.(!top - i)))

(* digits (no sign) with the point [scale] digits from the right, zero-padded: "123400",4 -> "12.3400" *)
let scaled neg digits scale =
  let digits = if String.length digits <= scale then String.make (scale + 1 - String.length digits) '0' ^ digits else digits in
  let n = String.length digits in
  let body = if scale = 0 then digits else String.sub digits 0 (n - scale) ^ "." ^ String.sub digits (n - scale) scale in
  if neg && String.exists (fun c -> c <> '0' && c <> '.') body then "-" ^ body else body

(* 2.2.5.5.1.6: sign byte (0 = negative, 1 = nonnegative), then a 4/8/12/16-byte LE magnitude *)
let decimal_text (info : Tds_types.sqltype_info) s =
  let n = String.length s in
  if not (List.mem n [ 5; 9; 13; 17 ]) then bad "decimal: length %d" n;
  let sign = Char.code s.[0] in
  if sign > 1 then bad "decimal: sign byte %d" sign;
  scaled (sign = 0) (digits_of_le s 1 (n - 1)) info.scale

(* 2.2.5.5.1.4: money = i64 sent as the high i32 then the low u32; smallmoney = i32; both x 10^4 *)
let money_text s =
  let v =
    match String.length s with
    | 8 -> Int64.logor (Int64.shift_left (Int64.of_int (signed 4 (le s 0 4))) 32) (Int64.of_int (le s 4 4))
    | 4 -> Int64.of_int (signed 4 (le s 0 4))
    | n -> bad "money: length %d" n
  in
  let t = Int64.to_string v in
  let neg = t.[0] = '-' in
  scaled neg (if neg then String.sub t 1 (String.length t - 1) else t) 4

(* 2.2.5.5.1.7: Data1 u32, Data2 u16, Data3 u16 LE; Data4 8 bytes in order *)
let guid_text s =
  want "guid" 16 s;
  let h i = Printf.sprintf "%02X" (Char.code s.[i]) in
  let g l = String.concat "" (List.map h l) in
  String.concat "-"
    [ g [ 3; 2; 1; 0 ]; g [ 5; 4 ]; g [ 7; 6 ]; g [ 8; 9 ]; g [ 10; 11; 12; 13; 14; 15 ] ]

(* days since 0001-01-01 -> (y, m, d), proleptic Gregorian (civil_from_days, eras of 146097 days from 0000-03-01;
   0001-01-01 is day 306 of that count) *)
let civil days =
  let z = days + 306 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) in
  ((if m <= 2 then y + 1 else y), m, d)

let max_day = 3652058 (* 9999-12-31 *)
let day_1900 = 693595 (* 1900-01-01 *)

let date_text days =
  if days < 0 || days > max_day then bad "date: day %d out of range" days;
  let y, m, d = civil days in
  Printf.sprintf "%04d-%02d-%02d" y m d

let ticks_per_day = 864_000_000_000 (* 10^-7 s *)

let rec pow10 k = if k = 0 then 1 else 10 * pow10 (k - 1)

(* 2.2.5.5.1.8: time(n) ticks of 10^-n s -> 10^-7 s units since midnight *)
let time_ticks (info : Tds_types.sqltype_info) s off n =
  let t = le s off n * pow10 (7 - info.scale) in
  if t >= ticks_per_day then bad "time: %d ticks past midnight" t;
  t

(* 10^-7 s since midnight -> HH:MM:SS[.ffffff] (6 digits, the 7th truncated; none for scale 0) *)
let clock_text scale t =
  let secs = t / 10_000_000 in
  let hms = Printf.sprintf "%02d:%02d:%02d" (secs / 3600) (secs / 60 mod 60) (secs mod 60) in
  if scale = 0 then hms else Printf.sprintf "%s.%06d" hms (t mod 10_000_000 / 10)

let time_part (info : Tds_types.sqltype_info) s extra =
  let n = String.length s - extra in
  if n <> Tds_types.time_len info.scale then bad "time(%d): length %d" info.scale (String.length s);
  (n, time_ticks info s 0 n)

let datetime_text (info : Tds_types.sqltype_info) s =
  match info.token with
  | 0x29 (* TIMEN *) ->
      let _, t = time_part info s 0 in
      clock_text info.scale t
  | 0x2A (* DATETIME2N: time(n) then date *) ->
      let n, t = time_part info s 3 in
      date_text (le s n 3) ^ " " ^ clock_text info.scale t
  | _ (* 0x2B DATETIMEOFFSETN: time(n), date (both UTC), i16 offset minutes *) ->
      let n, t = time_part info s 5 in
      let days = le s n 3 in
      if days > max_day then bad "date: day %d out of range" days;
      let off = signed 2 (le s (n + 3) 2) in
      if off < -840 || off > 840 then bad "datetimeoffset: offset %d minutes" off;
      let local = (days * ticks_per_day) + t + (off * 600_000_000) in
      let ld = if local >= 0 then local / ticks_per_day else ((local + 1) / ticks_per_day) - 1 in
      let lt = local - (ld * ticks_per_day) in
      let a = abs off in
      Printf.sprintf "%s %s%c%02d:%02d" (date_text ld) (clock_text info.scale lt) (if off < 0 then '-' else '+')
        (a / 60) (a mod 60)

(* 2.2.5.5.1.2: datetime = i32 days since 1900-01-01, u32 1/300 s ticks; smalldatetime = u16 days, u16 minutes *)
let legacy_datetime_text s =
  match String.length s with
  | 8 ->
      let days = signed 4 (le s 0 4) and ticks = le s 4 4 in
      if ticks >= 300 * 86400 then bad "datetime: %d ticks past midnight" ticks;
      let ms = ((ticks * 10) + 1) / 3 in
      let secs = ms / 1000 in
      Printf.sprintf "%s %02d:%02d:%02d.%03d" (date_text (day_1900 + days)) (secs / 3600) (secs / 60 mod 60)
        (secs mod 60) (ms mod 1000)
  | 4 ->
      let days = le s 0 2 and mins = le s 2 2 in
      if mins >= 1440 then bad "smalldatetime: %d minutes past midnight" mins;
      Printf.sprintf "%s %02d:%02d:00" (date_text (day_1900 + days)) (mins / 60) (mins mod 60)
  | n -> bad "datetime: length %d" n

(* 2.2.5.1.2 COLLATION: LCID 20 bits, ColFlags 8 bits (fUTF8 = bit 6, so bit 26 of the u32), Version 4 bits, then
   SortId. CP1252 = the SQL_*_Cp1_* sort orders, or a Windows collation (SortId 0) of a Western European language *)
let cp1252_sort_ids = [ 51; 52; 53; 54; 183; 184; 185; 186 ]
let cp1252_langs = [ 0x06; 0x07; 0x09; 0x0A; 0x0B; 0x0C; 0x0F; 0x10; 0x13; 0x14; 0x16; 0x1D ]

let char_text (info : Tds_types.sqltype_info) s =
  let c = info.collation in
  if String.length c <> 5 then bad "code page: no collation";
  let w = le c 0 4 and sort_id = Char.code c.[4] in
  let lcid = w land 0xFFFFF in
  if w land (1 lsl 26) <> 0 then (if String.is_valid_utf_8 s then s else bad "malformed UTF-8")
  else if List.mem sort_id cp1252_sort_ids || (sort_id = 0 && List.mem (lcid land 0x3FF) cp1252_langs) then
    Tds_types.utf8_of_cp1252 s
  else bad "code page: LCID 0x%04X/SortId %d" lcid sort_id

(* the text Postgres prints for bytea, the [\x] the varbinary parameter side accepts *)
let binary_text s =
  let digits = "0123456789abcdef" in
  let n = String.length s in
  let b = Bytes.create (2 + (2 * n)) in
  Bytes.set b 0 '\\';
  Bytes.set b 1 'x';
  String.iteri
    (fun i c ->
      Bytes.set b (2 + (2 * i)) digits.[Char.code c lsr 4];
      Bytes.set b (3 + (2 * i)) digits.[Char.code c land 0xF])
    s;
  Bytes.unsafe_to_string b

let text (info : Tds_types.sqltype_info) s =
  (* 2.2.5.4.2: a fixed-length type carries exactly its implied size (the reader stores it in maxlen) *)
  (match info.token with
   | 0x30 | 0x32 | 0x34 | 0x38 | 0x7F | 0x3B | 0x3E | 0x3C | 0x7A | 0x3A | 0x3D -> want "fixed-length value" info.maxlen s
   | _ -> ());
  match info.token with
  (* 2.2.5.5.1.1 *)
  | 0x32 | 0x68 (* BIT / BITN *) -> want "bit" 1 s; if s.[0] = '\x00' then "false" else "true"
  | 0x30 (* INT1: tinyint is unsigned *) -> want "tinyint" 1 s; string_of_int (Char.code s.[0])
  | 0x34 | 0x38 | 0x7F | 0x26 (* INT2 / INT4 / INT8 / INTN *) -> (
      match String.length s with
      | 1 when info.token = 0x26 -> string_of_int (Char.code s.[0])
      | (2 | 4) as n -> string_of_int (signed n (le s 0 n))
      | 8 -> Int64.to_string (le64 s 0)
      | n -> bad "int: length %d" n)
  (* 2.2.5.5.1.5 *)
  | 0x3B | 0x3E | 0x6D (* FLT4 / FLT8 / FLTN *) -> float_text s
  (* 2.2.5.5.1.6 *)
  | 0x6A | 0x6C (* DECIMALN / NUMERICN *) -> decimal_text info s
  (* 2.2.5.5.1.4 *)
  | 0x3C | 0x7A | 0x6E (* MONEY / MONEY4 / MONEYN *) -> money_text s
  (* 2.2.5.5.1.7 *)
  | 0x24 (* GUID *) -> guid_text s
  (* 2.2.5.5.1.8 *)
  | 0x28 (* DATEN *) -> want "date" 3 s; date_text (le s 0 3)
  | 0x29 | 0x2A | 0x2B (* TIMEN / DATETIME2N / DATETIMEOFFSETN *) -> datetime_text info s
  (* 2.2.5.5.1.2 *)
  | 0x3D | 0x3A | 0x6F (* DATETIME / DATETIM4 / DATETIMN *) -> legacy_datetime_text s
  (* 2.2.5.5.1.3: Unicode types are UTF-16LE; the others in the column collation's code page *)
  | 0xEF | 0xE7 | 0x63 (* NCHAR / NVARCHAR / NTEXT *) -> Tds_buf.utf8_of_utf16le s
  | 0xAF | 0xA7 | 0x23 (* BIGCHAR / BIGVARCHR / TEXT *) -> char_text info s
  | 0xAD | 0xA5 | 0x22 (* BIGBINARY / BIGVARBIN / IMAGE *) -> binary_text s
  (* 2.2.5.5.3 / 2.2.5.5.4 / 2.2.5.5.2: refused *)
  | 0xF1 -> bad "unsupported: xml"
  | 0x62 -> bad "unsupported: sql_variant"
  | 0xF0 -> bad "unsupported: udt"
  | t -> bad "unsupported: TYPE_INFO 0x%02X" t

let decode info raw =
  match raw with
  | None -> Ok None
  | Some s -> (
      try Ok (Some (text info s)) with
      | Bad e -> Error e
      | Failure e | Invalid_argument e -> Error e)
