(* TYPE_INFO (MS-TDS 2.2.5.6), parameter values (2.2.5.5.1), @params text *)
module B = Tds_buf

type sqltype =
  | Bit
  | Int of [ `I1 | `I2 | `I4 | `I8 ]
  | Float of [ `F4 | `F8 ]
  | Decimal of int * int
  | Nvarchar of int option
  | Varchar of int option
  | Guid
  | Date
  | Datetime2 of int
  | Datetimeoffset of int
  | Varbinary of int option
  | Unsupported of string

type value =
  | Null
  | Bool of bool
  | Int of int64
  | Float of float
  | Decimal of { negative : bool; digits : string; scale : int }
  | Text of string
  | Bytes of string
  | Date of int
  | Datetime2 of { days : int; ticks : int64; scale : int }
  | Datetimeoffset of { days : int; ticks : int64; scale : int; offset_min : int }
  | Guid of string

(* writer type bytes, 2.2.5.4.3 (BYTELEN / USHORTLEN types); the reader matches the raw bytes, named inline *)
let t_guid = 0x24 and t_intn = 0x26 and t_bitn = 0x68 and t_decimaln = 0x6A and t_fltn = 0x6D
let t_daten = 0x28 and t_datetime2n = 0x2A and t_dtoffsetn = 0x2B
let t_bigvarbin = 0xA5 and t_bigvarchr = 0xA7 and t_nvarchar = 0xE7

(* 2.2.5.1.2: LCID 0x0409 (20 bits LE), ColFlags fIgnoreCase|fIgnoreKana|fIgnoreWidth (0xD0 in byte 2's high
   nibble), byte 3 = fBinary/fBinary2/fUTF8/reserved 0 and Version 0, SortId 0x34 (SQL_Latin1_General_CP1_CI_AS) *)
let default_collation = "\x09\x04\xD0\x00\x34"
let plp_chunk = 8000
let invalid fmt = Printf.ksprintf invalid_arg fmt

(* 2.2.5.5.1.6: sign byte + 4/8/12/16-byte magnitude by precision *)
let decimal_len p =
  if p >= 1 && p <= 9 then 5
  else if p <= 19 && p >= 10 then 9
  else if p <= 28 && p >= 20 then 13
  else if p <= 38 && p >= 29 then 17
  else invalid "tds: decimal precision %d outside 1..38" p

(* 2.2.5.5.1.8: time(n) is 3/4/5 bytes *)
let time_len s =
  if s >= 0 && s <= 2 then 3
  else if s <= 4 && s >= 3 then 4
  else if s <= 7 && s >= 5 then 5
  else invalid "tds: time scale %d outside 0..7" s

let check_scale s = ignore (time_len s)

let check_size what lim = function
  | None -> ()
  | Some n -> if n < 1 || n > lim then invalid "tds: %s(%d) outside 1..%d" what n lim

let check (t : sqltype) =
  match t with
  | Decimal (p, s) -> ignore (decimal_len p); if s < 0 || s > p then invalid "tds: decimal(%d,%d) scale" p s
  | Datetime2 s | Datetimeoffset s -> check_scale s
  | Nvarchar n -> check_size "nvarchar" 4000 n
  | Varchar n -> check_size "varchar" 8000 n
  | Varbinary n -> check_size "varbinary" 8000 n
  | Unsupported name -> invalid "tds: unsupported parameter type %s" name
  | Bit | Int _ | Float _ | Guid | Date -> ()

let size_int = function `I1 -> 1 | `I2 -> 2 | `I4 -> 4 | `I8 -> 8
let size_flt = function `F4 -> 4 | `F8 -> 8

(* 2.2.5.6 TYPE_INFO for a parameter; the n-types (2.2.5.4.3) so NULL is expressible *)
let write_type_info (t : sqltype) b =
  check t;
  let var tok max_bytes coll =
    B.w_u8 b tok;
    B.w_u16 b (match max_bytes with None -> 0xFFFF | Some n -> n);
    if coll then Buffer.add_string b default_collation
  in
  match t with
  | Bit -> B.w_u8 b t_bitn; B.w_u8 b 1
  | Int k -> B.w_u8 b t_intn; B.w_u8 b (size_int k)
  | Float k -> B.w_u8 b t_fltn; B.w_u8 b (size_flt k)
  | Decimal (p, s) -> B.w_u8 b t_decimaln; B.w_u8 b (decimal_len p); B.w_u8 b p; B.w_u8 b s
  | Guid -> B.w_u8 b t_guid; B.w_u8 b 16
  | Date -> B.w_u8 b t_daten (* DATENTYPE MUST NOT have a TYPE_VARLEN *)
  | Datetime2 s -> B.w_u8 b t_datetime2n; B.w_u8 b s (* SCALE without PRECISION *)
  | Datetimeoffset s -> B.w_u8 b t_dtoffsetn; B.w_u8 b s
  | Nvarchar n -> var t_nvarchar (Option.map (fun n -> 2 * n) n) true (* maxlen in bytes *)
  | Varchar n -> var t_bigvarchr n true
  | Varbinary n -> var t_bigvarbin n false
  | Unsupported _ -> assert false

(* n bytes of v, little-endian *)
let w_le b (v : int64) n =
  for i = 0 to n - 1 do
    B.w_u8 b (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * i)) 0xFFL))
  done

(* decimal digit string -> n-byte LE magnitude, by repeated division by 256 *)
let magnitude digits n =
  let d = Array.init (String.length digits) (fun i -> Char.code digits.[i] - 48) in
  let out = Bytes.make n '\x00' in
  for i = 0 to n - 1 do
    let rem = ref 0 in
    Array.iteri (fun j x -> let cur = (!rem * 10) + x in d.(j) <- cur / 256; rem := cur mod 256) d;
    Bytes.set out i (Char.chr !rem)
  done;
  if Array.exists (fun x -> x <> 0) d then invalid "tds: decimal magnitude exceeds %d bytes" n;
  Bytes.to_string out

let strip_zeros s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n - 1 && s.[!i] = '0' do incr i done;
  String.sub s !i (n - !i)

let pow10 k = let r = ref 1L in for _ = 1 to k do r := Int64.mul !r 10L done; !r

(* value scale vs type scale: rescale up only (exact); down would round *)
let rescale ~what ~vs ~ts =
  if vs < 0 || vs > ts then invalid "tds: %s value scale %d exceeds the declared scale %d" what vs ts;
  ts - vs

(* CP1252 bytes 0x80..0x9F (the code page the default collation names); bytes 0x81 0x8D 0x8F 0x90 0x9D are
   unassigned and map to the C1 code point of the same value, as Windows' MultiByteToWideChar does; 0xA0..0xFF
   are Latin-1 *)
let cp1252_high =
  [| 0x20AC; 0x81; 0x201A; 0x0192; 0x201E; 0x2026; 0x2020; 0x2021; 0x02C6; 0x2030; 0x0160; 0x2039; 0x0152; 0x8D;
     0x017D; 0x8F; 0x90; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2013; 0x2014; 0x02DC; 0x2122; 0x0161; 0x203A;
     0x0153; 0x9D; 0x017E; 0x0178 |]

let cp_of_cp1252 c = if c >= 0x80 && c <= 0x9F then cp1252_high.(c - 0x80) else c

let cp1252_of_cp u =
  if u < 0x80 || (u >= 0xA0 && u <= 0xFF) then Some u
  else
    let rec find i = if i = 32 then None else if cp1252_high.(i) = u then Some (0x80 + i) else find (i + 1) in
    find 0

let utf8_of_cp1252 s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int (cp_of_cp1252 (Char.code c)))) s;
  Buffer.contents b

let cp1252_of_utf8 s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i >= String.length s then Ok (Buffer.contents b)
    else
      let d = String.get_utf_8_uchar s i in
      if not (Uchar.utf_decode_is_valid d) then Error (Printf.sprintf "tds: invalid UTF-8 at byte %d" i)
      else
        let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
        match cp1252_of_cp u with
        | Some c -> Buffer.add_char b (Char.chr c); go (i + Uchar.utf_decode_length d)
        | None -> Error (Printf.sprintf "tds: U+%04X is not in CP1252; declare the parameter Nvarchar" u)
  in
  go 0

let w_plp b s =
  (* 2.2.5.2.3 PLP_BODY: UNKNOWN_PLP_LEN, *PLP_CHUNK (u32 length + bytes), PLP_TERMINATOR u32 0 *)
  w_le b 0xFFFFFFFFFFFFFFFEL 8;
  let n = String.length s in
  let rec go off =
    if off < n then begin
      let k = min plp_chunk (n - off) in
      B.w_u32 b k;
      Buffer.add_substring b s off k;
      go (off + k)
    end
  in
  go 0;
  B.w_u32 b 0

let w_var b max s =
  match max with
  | None -> w_plp b s
  | Some _ -> B.w_u16 b (String.length s); Buffer.add_string b s (* USHORTLEN + bytes, 2.2.5.4.3 *)

let w_time_date b ~what ~days ~ticks ~vs ~ts =
  let up = rescale ~what ~vs ~ts in
  (* range on the value's own scale first, so the rescaling multiply cannot wrap *)
  if ticks < 0L || ticks >= Int64.mul 86400L (pow10 vs) then invalid "tds: %s ticks %Ld out of range" what ticks;
  let ticks = Int64.mul ticks (pow10 up) in
  if days < 0 || days > 3652058 then invalid "tds: %s days %d outside 0001-01-01..9999-12-31" what days;
  w_le b ticks (time_len ts);
  w_le b (Int64.of_int days) 3

let mismatch (t : sqltype) what = invalid "tds: a %s value for a %s parameter" what (match t with
  | Unsupported n -> n | Bit -> "bit" | Int _ -> "int" | Float _ -> "float" | Decimal _ -> "decimal"
  | Nvarchar _ -> "nvarchar" | Varchar _ -> "varchar" | Guid -> "uniqueidentifier" | Date -> "date"
  | Datetime2 _ -> "datetime2" | Datetimeoffset _ -> "datetimeoffset" | Varbinary _ -> "varbinary")

let value_name = function
  | Null -> "null" | Bool _ -> "bool" | Int _ -> "int" | Float _ -> "float" | Decimal _ -> "decimal"
  | Text _ -> "text" | Bytes _ -> "bytes" | Date _ -> "date" | Datetime2 _ -> "datetime2"
  | Datetimeoffset _ -> "datetimeoffset" | Guid _ -> "guid"

let write_value (t : sqltype) (v : value) b =
  check t;
  match (t, v) with
  | (Nvarchar n | Varchar n | Varbinary n), Null -> (
      match n with None -> w_le b (-1L) 8 (* PLP_NULL *) | Some _ -> B.w_u16 b 0xFFFF (* CHARBIN_NULL *))
  | _, Null -> B.w_u8 b 0 (* GEN_NULL for BYTELEN types *)
  | Bit, Bool x -> B.w_u8 b 1; B.w_u8 b (if x then 1 else 0)
  | Int k, Int x ->
      let n = size_int k in
      let ok =
        match k with
        | `I1 -> x >= 0L && x <= 255L
        | `I2 -> x >= -32768L && x <= 32767L
        | `I4 -> x >= -2147483648L && x <= 2147483647L
        | `I8 -> true
      in
      if not ok then invalid "tds: %Ld out of range for a %d-byte int" x n;
      B.w_u8 b n; w_le b x n
  | Float _, Float x when not (Float.is_finite x) -> invalid "tds: float %h is not finite" x
  | Float `F4, Float x -> B.w_u8 b 4; w_le b (Int64.of_int32 (Int32.bits_of_float x)) 4
  | Float `F8, Float x -> B.w_u8 b 8; w_le b (Int64.bits_of_float x) 8
  | Decimal (p, s), Decimal { negative; digits; scale } ->
      if digits = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') digits) then
        invalid "tds: decimal digits %S" digits;
      let up = rescale ~what:"decimal" ~vs:scale ~ts:s in
      let d = strip_zeros (digits ^ String.make up '0') in
      if String.length d > p then invalid "tds: %d digits exceed decimal(%d,%d)" (String.length d) p s;
      let len = decimal_len p in
      B.w_u8 b len;
      (* 2.2.5.5.1.6: sign 0 = negative, 1 = nonnegative; -0 is sent as 0 *)
      B.w_u8 b (if negative && d <> "0" then 0 else 1);
      Buffer.add_string b (magnitude d (len - 1))
  | Guid, Guid g ->
      if String.length g <> 16 then invalid "tds: guid of %d bytes" (String.length g);
      B.w_u8 b 16; Buffer.add_string b g
  | Date, Date d ->
      if d < 0 || d > 3652058 then invalid "tds: date days %d outside 0001-01-01..9999-12-31" d;
      B.w_u8 b 3; w_le b (Int64.of_int d) 3
  | Datetime2 ts, Datetime2 { days; ticks; scale } ->
      B.w_u8 b (time_len ts + 3);
      w_time_date b ~what:"datetime2" ~days ~ticks ~vs:scale ~ts
  | Datetimeoffset ts, Datetimeoffset { days; ticks; scale; offset_min } ->
      if offset_min < -840 || offset_min > 840 then invalid "tds: offset %d outside -840..840" offset_min;
      B.w_u8 b (time_len ts + 5);
      w_time_date b ~what:"datetimeoffset" ~days ~ticks ~vs:scale ~ts;
      w_le b (Int64.of_int offset_min) 2
  | Nvarchar n, Text s ->
      let u = B.utf16le_of_utf8 s in
      Option.iter (fun n -> if String.length u > 2 * n then invalid "tds: text longer than nvarchar(%d)" n) n;
      w_var b n u
  | Varchar n, Text s ->
      (* text outside the collation's code page (CP1252, default_collation) is refused *)
      let s = match cp1252_of_utf8 s with Ok s -> s | Error e -> invalid "%s" e in
      Option.iter (fun n -> if String.length s > n then invalid "tds: text longer than varchar(%d)" n) n;
      w_var b n s
  | Varbinary n, Bytes s ->
      Option.iter (fun n -> if String.length s > n then invalid "tds: bytes longer than varbinary(%d)" n) n;
      w_var b n s
  | _, v -> mismatch t (value_name v)

let size_text = function None -> "max" | Some n -> string_of_int n

let declaration (t : sqltype) =
  check t;
  match t with
  | Bit -> "bit"
  | Int `I1 -> "tinyint"
  | Int `I2 -> "smallint"
  | Int `I4 -> "int"
  | Int `I8 -> "bigint"
  | Float `F4 -> "real"
  | Float `F8 -> "float"
  | Decimal (p, s) -> Printf.sprintf "decimal(%d,%d)" p s
  | Nvarchar n -> Printf.sprintf "nvarchar(%s)" (size_text n)
  | Varchar n -> Printf.sprintf "varchar(%s)" (size_text n)
  | Guid -> "uniqueidentifier"
  | Date -> "date"
  | Datetime2 s -> Printf.sprintf "datetime2(%d)" s
  | Datetimeoffset s -> Printf.sprintf "datetimeoffset(%d)" s
  | Varbinary n -> Printf.sprintf "varbinary(%s)" (size_text n)
  | Unsupported _ -> assert false

(* @[A-Za-z_][A-Za-z0-9_]*: the name is spliced into the @params T-SQL text *)
let check_name n =
  let alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' in
  let ok =
    String.length n >= 2 && n.[0] = '@' && alpha n.[1]
    && String.for_all (fun c -> alpha c || (c >= '0' && c <= '9')) (String.sub n 1 (String.length n - 1))
  in
  if not ok then invalid "tds: parameter name %S is not @[A-Za-z_][A-Za-z0-9_]*" n

let params_declaration l =
  String.concat "," (List.map (fun (n, t) -> check_name n; n ^ " " ^ declaration t) l)

(* reader *)

type sqltype_info = {
  token : int;
  maxlen : int;
  precision : int;
  scale : int;
  collation : string;
  plp : bool;
}

let info token maxlen = { token; maxlen; precision = 0; scale = 0; collation = ""; plp = false }

let read_type_info c =
  let tok = B.r_u8 c in
  let fixed n = info tok n in
  let bytelen () = info tok (B.r_u8 c) in
  let ushort coll =
    let m = B.r_u16 c in
    let collation = if coll then B.r_bytes c 5 else "" in
    { (info tok m) with collation; plp = m = 0xFFFF }
  in
  let longlen coll =
    let m = B.r_u32 c in
    { (info tok m) with collation = (if coll then B.r_bytes c 5 else "") }
  in
  let scaled extra =
    let s = B.r_u8 c in
    if s > 7 then failwith (Printf.sprintf "tds: TYPE_INFO 0x%02X scale %d over 7" tok s);
    { (info tok (time_len s + extra)) with scale = s }
  in
  match tok with
  (* 2.2.5.4.2: no TYPE_VARLEN *)
  | 0x30 (* INT1 *) | 0x32 (* BIT *) -> fixed 1
  | 0x34 (* INT2 *) -> fixed 2
  | 0x38 (* INT4 *) | 0x3A (* DATETIM4 *) | 0x3B (* FLT4 *) | 0x7A (* MONEY4 *) -> fixed 4
  | 0x7F (* INT8 *) | 0x3C (* MONEY *) | 0x3D (* DATETIME *) | 0x3E (* FLT8 *) -> fixed 8
  (* 2.2.5.4.3 BYTELEN_TYPE *)
  | 0x24 (* GUID *) | 0x26 (* INTN *) | 0x68 (* BITN *) | 0x6D (* FLTN *) | 0x6E (* MONEYN *) | 0x6F (* DATETIMN *)
    ->
      bytelen ()
  | 0x6A (* DECIMALN *) | 0x6C (* NUMERICN *) ->
      let m = B.r_u8 c in
      let p = B.r_u8 c in
      let s = B.r_u8 c in
      { (info tok m) with precision = p; scale = s } (* 2.2.5.6: PRECISION SCALE *)
  | 0x28 -> fixed 3 (* DATEN: no TYPE_VARLEN *)
  | 0x29 -> scaled 0 (* TIMEN: SCALE only *)
  | 0x2A -> scaled 3 (* DATETIME2N: time + 3-byte date *)
  | 0x2B -> scaled 5 (* DATETIMEOFFSETN: + 2-byte offset *)
  (* USHORTLEN_TYPE; COLLATION only for the character types *)
  | 0xA5 (* BIGVARBIN *) | 0xAD (* BIGBINARY *) -> ushort false
  | 0xA7 (* BIGVARCHR *) | 0xAF (* BIGCHAR *) | 0xE7 (* NVARCHAR *) | 0xEF (* NCHAR *) -> ushort true
  (* LONGLEN_TYPE *)
  | 0x23 (* TEXT *) | 0x63 (* NTEXT *) -> longlen true
  | 0x22 (* IMAGE *) | 0x62 (* SSVARIANT *) -> longlen false
  | 0xF1 (* XML *) ->
      (* XML_INFO: SCHEMA_PRESENT, then DbName B_VARCHAR, OwningSchema B_VARCHAR, XmlSchemaCollection US_VARCHAR *)
      if B.r_u8 c = 1 then (ignore (B.r_b_varchar c); ignore (B.r_b_varchar c); ignore (B.r_us_varchar c));
      { (info tok 0xFFFF) with plp = true }
  | 0xF0 (* UDT *) ->
      (* UDT_INFO (COLMETADATA): MaxByteSize u16, DbName, SchemaName, TypeName B_VARCHAR, AssemblyQualifiedName
         US_VARCHAR *)
      ignore (B.r_u16 c);
      ignore (B.r_b_varchar c); ignore (B.r_b_varchar c); ignore (B.r_b_varchar c); ignore (B.r_us_varchar c);
      { (info tok 0xFFFF) with plp = true }
  | t -> failwith (Printf.sprintf "tds: unknown TYPE_INFO type 0x%02X" t)

let sqltype_of_info i : sqltype =
  let size_or_max n = if i.plp then None else Some n in
  match i.token with
  | 0x26 | 0x30 | 0x34 | 0x38 | 0x7F -> (
      match i.maxlen with
      | 1 -> Int `I1
      | 2 -> Int `I2
      | 4 -> Int `I4
      | 8 -> Int `I8
      | n -> Unsupported (Printf.sprintf "int%d" n))
  | 0x68 | 0x32 -> Bit
  | 0x6D | 0x3B | 0x3E -> (
      match i.maxlen with 4 -> Float `F4 | 8 -> Float `F8 | n -> Unsupported (Printf.sprintf "float%d" n))
  | 0x6A | 0x6C -> Decimal (i.precision, i.scale)
  | 0x24 -> Guid
  | 0x28 -> Date
  | 0x2A -> Datetime2 i.scale
  | 0x2B -> Datetimeoffset i.scale
  | 0xE7 -> Nvarchar (size_or_max (i.maxlen / 2))
  | 0xA7 -> Varchar (size_or_max i.maxlen)
  | 0xA5 -> Varbinary (size_or_max i.maxlen)
  | t ->
      Unsupported
        (match t with
        | 0x3C | 0x6E | 0x7A -> "money"
        | 0x3A | 0x3D | 0x6F -> "datetime"
        | 0x29 -> "time"
        | 0xAD -> "binary"
        | 0xAF -> "char"
        | 0xEF -> "nchar"
        | 0x23 -> "text"
        | 0x63 -> "ntext"
        | 0x22 -> "image"
        | 0x62 -> "sql_variant"
        | 0xF1 -> "xml"
        | 0xF0 -> "udt"
        | t -> Printf.sprintf "0x%02X" t)
