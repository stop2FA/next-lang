(* SQLBatch (MS-TDS 2.2.6.7), ALL_HEADERS (2.2.5.3) *)
module B = Tds_buf

let all_headers ?(outstanding = 1) tx =
  let b = Buffer.create 22 in
  B.w_u32 b 22; (* TotalLength, including itself *)
  B.w_u32 b 18; (* HeaderLength, including itself *)
  B.w_u16 b 0x0002; (* Transaction Descriptor, 2.2.5.3.2 *)
  B.w_u64 b tx;
  B.w_u32 b outstanding;
  Buffer.contents b

let encode ?outstanding ~tx text = all_headers ?outstanding tx ^ B.utf16le_of_utf8 text
