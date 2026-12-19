(* RPC request (MS-TDS 2.2.6.6) *)
module B = Tds_buf
module T = Tds_types

type proc = Proc_id of int | Proc_name of string
type param = { name : string; status : int; ty : T.sqltype; v : T.value }

let guard f = try Ok (f ()) with Invalid_argument m | Failure m -> Error m

let w_param b p =
  B.w_b_varchar b p.name;
  B.w_u8 b p.status;
  T.write_type_info p.ty b;
  T.write_value p.ty p.v b

let encode_param p = guard (fun () -> let b = Buffer.create 32 in w_param b p; Buffer.contents b)

let encode ?outstanding ~tx proc params =
  guard (fun () ->
    let b = Buffer.create 256 in
    Buffer.add_string b (Tds_batch.all_headers ?outstanding tx);
    (match proc with
    | Proc_id id -> B.w_u16 b 0xFFFF; B.w_u16 b id (* ProcIDSwitch ProcID *)
    | Proc_name n -> B.w_us_varchar b n);
    B.w_u16 b 0; (* OptionFlags: fWithRecomp, fNoMetaData, fReuseMetaData all 0 *)
    List.iter (w_param b) params;
    Buffer.contents b)

let sp_executesql = 10

let encode_execute_sql ~tx ~stmt ~params =
  let text v = { name = ""; status = 0; ty = T.Nvarchar None; v = T.Text v } in
  match guard (fun () -> T.params_declaration (List.map (fun (n, t, _) -> (n, t)) params)) with
  | Error e -> Error e
  | Ok decl ->
      let head = if params = [] then [ text stmt ] else [ text stmt; text decl ] in
      encode ~tx (Proc_id sp_executesql) (head @ List.map (fun (name, ty, v) -> { name; status = 0; ty; v }) params)
