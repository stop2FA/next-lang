(* PRELOGIN (MS-TDS 2.2.6.5) *)
type encryption = [ `Off | `On | `Not_sup | `Req ]
type reply = { version : int * int; encryption : encryption; instance_ok : bool; mars : bool }

let enc_byte = function `Off -> 0 | `On -> 1 | `Not_sup -> 2 | `Req -> 3

let enc_of_byte = function
  | 0 -> Some `Off | 1 -> Some `On | 2 -> Some `Not_sup | 3 -> Some `Req | _ -> None

let be16 b n = Buffer.add_char b (Char.chr ((n lsr 8) land 0xFF)); Buffer.add_char b (Char.chr (n land 0xFF))

let encode ~encryption ~version:(major, minor) =
  (* (token, data); offsets are from the payload start, after the option table (5 bytes each) and terminator *)
  let opts =
    [ 0x00, String.init 6 (fun i -> Char.chr (match i with 0 -> major land 0xFF | 1 -> minor land 0xFF | _ -> 0));
      0x01, String.make 1 (Char.chr (enc_byte encryption));
      0x02, "\x00";
      0x03, "\x00\x00\x00\x00";
      0x04, "\x00" ]
  in
  let tbl = (5 * List.length opts) + 1 in
  let b = Buffer.create 64 in
  let _ =
    List.fold_left
      (fun off (tok, d) ->
        Buffer.add_char b (Char.chr tok); be16 b off; be16 b (String.length d); off + String.length d)
      tbl opts
  in
  Buffer.add_char b '\xFF';
  List.iter (fun (_, d) -> Buffer.add_string b d) opts;
  Buffer.contents b

exception Bad of string

let decode s =
  let n = String.length s in
  let u8 i = Char.code s.[i] in
  let u16 i = (u8 i lsl 8) lor u8 (i + 1) in
  try
    let rec scan i acc =
      if i >= n then raise (Bad "prelogin: missing terminator")
      else if u8 i = 0xFF then acc
      else begin
        if i + 5 > n then raise (Bad "prelogin: truncated option header");
        let off = u16 (i + 1) and len = u16 (i + 3) in
        (* offsets must clear the option table, including its terminator *)
        let tbl_end = let rec f j = if j >= n then n else if u8 j = 0xFF then j + 1 else f (j + 5) in f i in
        if off < tbl_end then raise (Bad (Printf.sprintf "prelogin: option 0x%02x offset %d inside option table" (u8 i) off));
        if off + len > n then raise (Bad (Printf.sprintf "prelogin: option 0x%02x offset %d length %d outside payload" (u8 i) off len));
        scan (i + 5) ((u8 i, String.sub s off len) :: acc)
      end
    in
    let opts = scan 0 [] in
    let find t = List.assoc_opt t opts in
    let version =
      match find 0x00 with
      | Some d when String.length d >= 2 -> (Char.code d.[0], Char.code d.[1])
      | _ -> (0, 0)
    in
    let encryption =
      match find 0x01 with
      | Some d when String.length d >= 1 -> (
          match enc_of_byte (Char.code d.[0]) with
          | Some e -> e
          | None -> raise (Bad "prelogin: bad ENCRYPTION value"))
      | _ -> raise (Bad "prelogin: missing ENCRYPTION option")
    in
    let instance_ok = match find 0x02 with Some d -> d = "" || d.[0] = '\x00' | None -> true in
    let mars = match find 0x04 with Some d -> d <> "" && d.[0] = '\x01' | None -> false in
    Ok { version; encryption; instance_ok; mars }
  with Bad m -> Error m
