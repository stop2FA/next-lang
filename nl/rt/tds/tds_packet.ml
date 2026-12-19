type ptype = Sql_batch | Rpc | Reply | Attention | Login7 | Prelogin
type header = { ptype : ptype; status : int; length : int; spid : int; packet_id : int }

let eom = 0x01
let reset_bit = 0x08

let ptype_to_int = function
  | Sql_batch -> 0x01 | Rpc -> 0x03 | Reply -> 0x04 | Attention -> 0x06 | Login7 -> 0x10 | Prelogin -> 0x12

let ptype_of_int = function
  | 0x01 -> Sql_batch | 0x03 -> Rpc | 0x04 -> Reply | 0x06 -> Attention | 0x10 -> Login7 | 0x12 -> Prelogin
  | n -> failwith (Printf.sprintf "Tds_packet: unknown packet type 0x%02x" n)

let encode_header h =
  let b = Bytes.create 8 in
  Bytes.set_uint8 b 0 (ptype_to_int h.ptype);
  Bytes.set_uint8 b 1 h.status;
  Bytes.set_uint16_be b 2 h.length;
  Bytes.set_uint16_be b 4 h.spid;
  Bytes.set_uint8 b 6 (h.packet_id land 0xFF);
  Bytes.set_uint8 b 7 0;
  Bytes.to_string b

let decode_header s =
  if String.length s < 8 then failwith "Tds_packet: short header";
  let length = String.get_uint16_be s 2 in
  if length < 8 then failwith (Printf.sprintf "Tds_packet: packet length %d < 8" length);
  { ptype = ptype_of_int (String.get_uint8 s 0); status = String.get_uint8 s 1; length;
    spid = String.get_uint16_be s 4; packet_id = String.get_uint8 s 6 }

let encode_message ptype ~status ~packet_size payload =
  if packet_size <= 8 || packet_size > 65535 then invalid_arg "Tds_packet.encode_message: packet_size";
  let room = packet_size - 8 and n = String.length payload in
  let count = max 1 ((n + room - 1) / room) in
  List.init count (fun i ->
      let off = i * room in
      let len = min room (n - off) in
      let status = if i = count - 1 then status lor eom else status in
      encode_header { ptype; status; length = 8 + len; spid = 0; packet_id = (i + 1) land 0xFF }
      ^ String.sub payload off len)

let read_message read =
  let rec go first acc =
    let h = decode_header (read 8) in
    let body = read (h.length - 8) in
    let first = match first with None -> h | Some f -> f in
    let acc = body :: acc in
    if h.status land eom <> 0 then (first, String.concat "" (List.rev acc)) else go (Some first) acc
  in
  go None []
