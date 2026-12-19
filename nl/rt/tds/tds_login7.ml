(* LOGIN7 (MS-TDS 2.2.6.4) *)
module B = Tds_buf

type login = {
  hostname : string; username : string; password : string; appname : string; servername : string;
  database : string; packet_size : int; read_only_intent : bool; client_lcid : int;
}

let scramble s =
  String.map (fun c -> let x = Char.code c in Char.chr ((((x lsl 4) land 0xF0) lor (x lsr 4)) lxor 0xA5)) s

let ext_index = 5 (* position of `Ext in [fields] *)
let fixed_len = 94 (* 36 header bytes + 9 offset/length pairs (36) + ClientID 6 + 3 pairs (12) + cbSSPILong 4 *)

let encode l =
  let pw = scramble (B.utf16le_of_utf8 l.password) in
  (* fields in data-section order; the extension slot is a 4-byte DWORD, counted as 4 length units *)
  let u16s s = B.utf16le_of_utf8 s in
  let fields =
    [ `S l.hostname; `S l.username; `P pw; `S l.appname; `S l.servername; `Ext; `S "nl_rt.tds"; `S "us_english";
      `S l.database ]
  in
  let data = Buffer.create 128 in
  let table =
    List.map
      (fun f ->
        let off = fixed_len + Buffer.length data in
        match f with
        | `S s -> Buffer.add_string data (u16s s); (off, B.utf16_length s)
        | `P p -> Buffer.add_string data p; (off, String.length p / 2)
        | `Ext -> Buffer.add_string data "\x00\x00\x00\x00"; (off, 4))
      fields
  in
  (* the ibExtension/cbExtension slot: the DWORD holding the FeatureExt offset, patched below *)
  let ext_slot = List.nth table ext_index in
  let feat_off = fixed_len + Buffer.length data in
  let feat = "\x0A\x01\x00\x00\x00\x01\xFF" in
  let total = feat_off + String.length feat in
  let b = Buffer.create total in
  B.w_u32 b total; B.w_u32 b 0x74000004; B.w_u32 b l.packet_size; B.w_u32 b 0x07000000;
  B.w_u32 b 0; B.w_u32 b 0;
  B.w_u8 b 0xE0; B.w_u8 b 0x03; B.w_u8 b (if l.read_only_intent then 0x20 else 0); B.w_u8 b 0x18;
  B.w_i32 b 0; B.w_u32 b l.client_lcid;
  List.iter (fun (o, n) -> B.w_u16 b o; B.w_u16 b n) table;
  Buffer.add_string b "\x00\x00\x00\x00\x00\x00";
  for _ = 1 to 3 do B.w_u16 b total; B.w_u16 b 0 done;
  B.w_u32 b 0;
  assert (Buffer.length b = fixed_len);
  Buffer.add_buffer b data;
  Buffer.add_string b feat;
  (* patch the extension DWORD (FeatureExt offset) *)
  let bytes = Buffer.to_bytes b in
  let ext_off, _ = ext_slot in
  Bytes.set_int32_le bytes ext_off (Int32.of_int feat_off);
  Bytes.to_string bytes
