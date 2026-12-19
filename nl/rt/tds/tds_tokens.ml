(* token stream decoder (MS-TDS 2.2.7). All integers little-endian; strings UTF-16LE. *)
module B = Tds_buf
module Ty = Tds_types

type column = { name : string; typ : Ty.sqltype_info; nullable : bool; flags : int }

type done_ = { kind : [ `Done | `Done_in_proc | `Done_proc ]; status : int; cur_cmd : int; count : int64 option }

type token =
  | Col_metadata of column list
  | Row of string option list
  | Nbc_row of string option list
  | Done of done_
  | Return_value
  | Return_status of int32
  | Error of msg
  | Info of msg
  | Env_change of env
  | Login_ack of { version : string; prog : string }
  | Order
  | Feature_ext_ack of (int * string) list
  | Col_info
  | Tab_name

and msg = { number : int32; state : int; cls : int; text : string; server : string; proc : string; line : int32 }

and env =
  | Database of string * string
  | Packet_size of int
  | Collation of string
  | Begin_tx of int64
  | Commit_tx of int64
  | Rollback_tx of int64
  | Reset_ack
  | Routing
  | Other of int

(* a malformed stream that is not a plain truncation *)
exception Bad of string

let bad fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt

(* reads in wire order explicitly (List.init / List.map leave the call order unspecified) *)
let in_order f xs = List.rev (List.fold_left (fun acc x -> f x :: acc) [] xs)

(* 2.2.5.2.3 PLP_BODY: u64 ULONGLONGLEN / UNKNOWN_PLP_LEN 0xFF..FE / PLP_NULL 0xFF..FF, then PLP_CHUNKs (u32 len,
   bytes) up to the u32 0 PLP_TERMINATOR; the stated length is checked against the chunks ("SHOULD validate") *)
let plp c =
  let total = B.r_u64 c in
  if total = -1L then None
  else begin
    let b = Buffer.create 64 in
    let rec chunks () =
      let n = B.r_u32 c in
      if n > 0 then (Buffer.add_string b (B.r_bytes c n); chunks ())
    in
    chunks ();
    if total <> -2L && Int64.of_int (Buffer.length b) <> total then
      bad "PLP stated length %Ld but chunks carry %d bytes" total (Buffer.length b);
    Some (Buffer.contents b)
  end

(* one TYPE_VARBYTE (2.2.5.2.3) for a column of this TYPE_INFO, as raw bytes; None = NULL *)
let value (t : Ty.sqltype_info) c =
  match t.token with
  (* 2.2.5.4.2 fixed-length: no length prefix, never NULL *)
  | 0x30 | 0x32 | 0x34 | 0x38 | 0x7F | 0x3B | 0x3E | 0x3C | 0x7A | 0x3A | 0x3D -> Some (B.r_bytes c t.maxlen)
  (* 2.2.5.4.3 BYTELEN types: GEN_NULL = length 0 *)
  | 0x24 | 0x26 | 0x68 | 0x6D | 0x6E | 0x6F | 0x6A | 0x6C | 0x28 | 0x29 | 0x2A | 0x2B ->
      let n = B.r_u8 c in
      if n = 0 then None else Some (B.r_bytes c n)
  (* USHORTLEN char/binary: CHARBIN_NULL 0xFFFF, or PLP when the TYPE_VARLEN was 0xFFFF; XML/UDT are PLP *)
  | 0xA5 | 0xA7 | 0xAD | 0xAF | 0xE7 | 0xEF | 0xF1 | 0xF0 ->
      if t.plp then plp c
      else
        let n = B.r_u16 c in
        if n = 0xFFFF then None else Some (B.r_bytes c n)
  (* TEXT/NTEXT/IMAGE (2.2.7.20): [TextPointer B_VARBYTE, Timestamp 8 bytes] Data LONGLEN; a NULL carries no
     TextPointer/Timestamp (TextPointer length 0); the 4-byte CHARBIN_NULL 0xFFFFFFFF is also NULL *)
  | 0x23 | 0x63 | 0x22 ->
      let tp = B.r_u8 c in
      if tp = 0 then None
      else begin
        ignore (B.r_bytes c tp);
        ignore (B.r_bytes c 8);
        let n = B.r_u32 c in
        if n = 0xFFFFFFFF then None else Some (B.r_bytes c n)
      end
  (* SSVARIANT: LONGLEN, GEN_NULL = length 0; the raw variant body is not decoded *)
  | 0x62 ->
      let n = B.r_u32 c in
      if n = 0 then None else Some (B.r_bytes c n)
  | t -> bad "no value layout for TYPE_INFO 0x%02X" t

(* 2.2.7.4 ColumnData: UserType u32, Flags u16, TYPE_INFO, [TableName] (TEXT/NTEXT/IMAGE only), ColName *)
let column c =
  ignore (B.r_u32 c);
  let flags = B.r_u16 c in
  if flags land 0x0800 <> 0 then bad "COLMETADATA: encrypted column (fEncrypted) not supported";
  let typ = Ty.read_type_info c in
  (match typ.token with
   | 0x23 | 0x63 | 0x22 ->
       (* TableName = NumParts 1*PartName US_VARCHAR *)
       for _ = 1 to B.r_u8 c do ignore (B.r_us_varchar c) done
   | _ -> ());
  let name = B.r_b_varchar c in
  { name; typ; nullable = flags land 1 <> 0; flags }

let col_metadata c =
  let n = B.r_u16 c in
  if n = 0xFFFF then [] (* NoMetaData *) else in_order (fun _ -> column c) (List.init n Fun.id)

(* 2.2.7.15: NullBitmap of ceil(ncols/8) bytes, column i NULL iff bit (i mod 8) of byte (i / 8) is set (LSB
   first); NULL columns are absent from AllColumnData *)
let nbc_row cols c =
  let bitmap = B.r_bytes c ((List.length cols + 7) / 8) in
  in_order
    (fun (i, (col : column)) ->
      if Char.code bitmap.[i / 8] land (1 lsl (i mod 8)) <> 0 then None else value col.typ c)
    (List.mapi (fun i col -> (i, col)) cols)

(* 2.2.7.6-8: Status u16, CurCmd u16, DoneRowCount u64 (TDS 7.2+) *)
let done_ kind c =
  let status = B.r_u16 c in
  let cur_cmd = B.r_u16 c in
  let n = B.r_u64 c in
  { kind; status; cur_cmd; count = (if status land 0x10 <> 0 then Some n else None) }

(* a Length u16 token body as its own cursor; the outer cursor moves past it whatever the body holds *)
let body c = B.cursor (B.r_bytes c (B.r_u16 c))

(* 2.2.7.10 / 2.2.7.13: Number i32, State u8, Class u8, MsgText US_VARCHAR, ServerName B_VARCHAR, ProcName
   B_VARCHAR, LineNumber i32 (TDS 7.2+) *)
let msg c =
  let b = body c in
  let number = Int32.of_int (B.r_i32 b) in
  let state = B.r_u8 b in
  let cls = B.r_u8 b in
  let text = B.r_us_varchar b in
  let server = B.r_b_varchar b in
  let proc = B.r_b_varchar b in
  let line = Int32.of_int (B.r_i32 b) in
  { number; state; cls; text; server; proc; line }

(* an 8-byte transaction descriptor carried in a B_VARBYTE *)
let descriptor what s =
  if String.length s <> 8 then bad "ENVCHANGE %s: descriptor of %d bytes, not 8" what (String.length s);
  B.r_i64 (B.cursor s)

(* 2.2.7.9: Type u8, NewValue, OldValue; the type table gives each value's shape *)
let env_change c =
  let b = body c in
  match B.r_u8 b with
  | 1 ->
      let nw = B.r_b_varchar b in
      Database (nw, B.r_b_varchar b)
  | 4 -> (
      let nw = B.r_b_varchar b in
      match int_of_string_opt nw with Some n -> Packet_size n | None -> bad "ENVCHANGE packet size %S" nw)
  | 7 -> Collation (B.r_b_varbyte b)
  | 8 -> Begin_tx (descriptor "begin" (B.r_b_varbyte b))
  | 9 ->
      ignore (B.r_b_varbyte b);
      Commit_tx (descriptor "commit" (B.r_b_varbyte b))
  | 10 ->
      ignore (B.r_b_varbyte b);
      Rollback_tx (descriptor "rollback" (B.r_b_varbyte b))
  | 18 -> Reset_ack
  | 20 -> Routing
  | t -> Other t

(* 2.2.7.14: Interface u8, TDSVersion DWORD, ProgName B_VARCHAR, ProgVersion 4 bytes *)
let login_ack c =
  let b = body c in
  ignore (B.r_u8 b);
  let v = B.r_bytes b 4 in
  let version = String.concat "" (List.init 4 (fun i -> Printf.sprintf "%02x" (Char.code v.[i]))) in
  let p = B.r_b_varchar b in
  ignore (B.r_bytes b 4);
  let n = ref (String.length p) in
  while !n > 0 && p.[!n - 1] = '\000' do decr n done;
  Login_ack { version; prog = String.sub p 0 !n }

(* 2.2.7.11: (FeatureId u8, FeatureAckDataLen u32, data)* up to the 0xFF TERMINATOR *)
let feature_ext_ack c =
  let rec go acc =
    match B.r_u8 c with
    | 0xFF -> List.rev acc
    | id ->
        let n = B.r_u32 c in
        go ((id, B.r_bytes c n) :: acc)
  in
  Feature_ext_ack (go [])

(* 2.2.7.19: ParamOrdinal u16, ParamName B_VARCHAR, Status u8, UserType u32, Flags u16, TYPE_INFO, value;
   the value is sliced to stay in step and dropped (output parameters are not supported) *)
let return_value c =
  ignore (B.r_u16 c);
  ignore (B.r_b_varchar c);
  ignore (B.r_u8 c);
  ignore (B.r_u32 c);
  if B.r_u16 c land 0x0800 <> 0 then bad "RETURNVALUE: encrypted parameter not supported";
  let t = Ty.read_type_info c in
  ignore (value t c);
  Return_value

let truncated m =
  let rec has i = i + 9 <= String.length m && (String.sub m i 9 = "truncated" || has (i + 1)) in
  has 0

let tokens s =
  let c = B.cursor s in
  let cols = ref None in
  let start = ref 0 and tok = ref 0 in
  let row k =
    match !cols with
    | None -> bad "token 0x%02X: ROW before any COLMETADATA" !tok
    | Some cs -> k cs
  in
  let rec go acc =
    if B.remaining c = 0 then Ok (List.rev acc)
    else begin
      start := c.pos;
      tok := B.r_u8 c;
      let t =
        match !tok with
        | 0x81 ->
            let cs = col_metadata c in
            cols := Some cs;
            Col_metadata cs
        | 0xD1 -> row (fun cs -> Row (in_order (fun (col : column) -> value col.typ c) cs))
        | 0xD2 -> row (fun cs -> Nbc_row (nbc_row cs c))
        | 0xFD -> Done (done_ `Done c)
        | 0xFE -> Done (done_ `Done_proc c)
        | 0xFF -> Done (done_ `Done_in_proc c)
        | 0xE3 -> Env_change (env_change c)
        | 0xAA -> Error (msg c)
        | 0xAB -> Info (msg c)
        | 0xAD -> login_ack c
        | 0xAE -> feature_ext_ack c
        | 0x79 -> Return_status (Int32.of_int (B.r_i32 c))
        | 0xAC -> return_value c
        | 0xA9 -> ignore (body c); Order
        | 0xA5 -> ignore (body c); Col_info
        | 0xA4 -> ignore (body c); Tab_name
        | n -> bad "token 0x%02X unknown" n
      in
      go (t :: acc)
    end
  in
  (* the single place cursor / TYPE_INFO / UTF-16 exceptions become an Error *)
  try go [] with
  | Bad m -> Result.Error (Printf.sprintf "%s (at offset %d)" m !start)
  | Failure m | Invalid_argument m ->
      if truncated m then Result.Error (Printf.sprintf "truncated token 0x%02X at offset %d: %s" !tok !start m)
      else Result.Error (Printf.sprintf "token 0x%02X at offset %d: %s" !tok !start m)

let final_count ts =
  List.fold_left
    (fun acc -> function
      | Done { kind = `Done | `Done_in_proc; count = Some n; _ } -> Some n
      | _ -> acc)
    None ts

let done_more d = d.status land 0x01 <> 0
let done_error d = d.status land 0x02 <> 0
let done_attn d = d.status land 0x20 <> 0
