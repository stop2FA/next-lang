let range name v lo hi =
  if v < lo || v > hi then invalid_arg (Printf.sprintf "Tds_buf.%s: %d out of range" name v)

let w_u8 b v = range "w_u8" v 0 255; Buffer.add_uint8 b v
let w_u16 b v = range "w_u16" v 0 65535; Buffer.add_uint16_le b v
let w_u32 b v = range "w_u32" v 0 0xFFFF_FFFF; Buffer.add_int32_le b (Int32.of_int v)
let w_u64 b v = Buffer.add_int64_le b v
let w_i32 b v = range "w_i32" v (-0x8000_0000) 0x7FFF_FFFF; Buffer.add_int32_le b (Int32.of_int v)
let w_i64 b v = Buffer.add_int64_le b v

let utf16le_of_utf8 s =
  let b = Buffer.create (2 * String.length s) in
  let rec go i =
    if i < String.length s then begin
      let d = String.get_utf_8_uchar s i in
      if not (Uchar.utf_decode_is_valid d) then failwith "Tds_buf.utf16le_of_utf8: invalid UTF-8";
      Buffer.add_utf_16le_uchar b (Uchar.utf_decode_uchar d);
      go (i + Uchar.utf_decode_length d)
    end
  in
  go 0;
  Buffer.contents b

let utf8_of_utf16le s =
  if String.length s land 1 = 1 then failwith "Tds_buf.utf8_of_utf16le: odd length";
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then begin
      let d = String.get_utf_16le_uchar s i in
      if not (Uchar.utf_decode_is_valid d) then failwith "Tds_buf.utf8_of_utf16le: unpaired surrogate";
      Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar d);
      go (i + Uchar.utf_decode_length d)
    end
  in
  go 0;
  Buffer.contents b

let utf16_length s = String.length (utf16le_of_utf8 s) / 2

let w_b_varchar b s =
  let u = utf16le_of_utf8 s in
  let n = String.length u / 2 in
  range "w_b_varchar" n 0 255;
  w_u8 b n;
  Buffer.add_string b u

let w_us_varchar b s =
  let u = utf16le_of_utf8 s in
  let n = String.length u / 2 in
  range "w_us_varchar" n 0 65535;
  w_u16 b n;
  Buffer.add_string b u

let w_b_varbyte b s =
  range "w_b_varbyte" (String.length s) 0 255;
  w_u8 b (String.length s);
  Buffer.add_string b s

type cursor = { s : string; mutable pos : int }

let cursor ?(pos = 0) s = { s; pos }
let remaining c = String.length c.s - c.pos

let need c n =
  if n < 0 || remaining c < n then
    failwith (Printf.sprintf "Tds_buf: truncated, need %d bytes at %d of %d" n c.pos (String.length c.s))

let take c n = need c n; let p = c.pos in c.pos <- p + n; p

let r_u8 c = let p = take c 1 in String.get_uint8 c.s p
let r_u16 c = let p = take c 2 in String.get_uint16_le c.s p
let r_i32 c = let p = take c 4 in Int32.to_int (String.get_int32_le c.s p)
let r_u32 c = r_i32 c land 0xFFFF_FFFF
let r_i64 c = let p = take c 8 in String.get_int64_le c.s p
let r_u64 = r_i64
let r_bytes c n = let p = take c n in String.sub c.s p n
let r_b_varchar c = let n = r_u8 c in utf8_of_utf16le (r_bytes c (2 * n))
let r_us_varchar c = let n = r_u16 c in utf8_of_utf16le (r_bytes c (2 * n))
let r_b_varbyte c = let n = r_u8 c in r_bytes c n
