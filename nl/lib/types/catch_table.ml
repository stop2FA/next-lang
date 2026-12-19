(* The catch table: each catchable row tag with its payload, the OCaml exception it stands for, the
   pattern and payload builder the emitter uses, its library and its targets. An [as] pattern is
   parenthesised, Stdlib names are qualified, and Eio's [Timeout] is the tag [Eio_timeout]. *)

type targets = Both | Ocaml

type entry = {
  tag : string;
  payload : string list;
  exn : string;
  pattern : string;
  build : string option;
  library : string option;
  targets : targets;
  eio_sub : bool;
}

(* [build] doubles as the pattern's variable: a Stdlib entry's payload is one bound variable *)
let std tag payload name build =
  let pattern = match build with None -> "Stdlib." ^ name | Some s -> "Stdlib." ^ name ^ " " ^ s in
  { tag; payload; exn = "Stdlib." ^ name; pattern; build; library = None; targets = Both; eio_sub = false }

let ocaml ?(eio_sub = false) tag payload exn pattern build library =
  { tag; payload; exn; pattern; build; library = Some library; targets = Ocaml; eio_sub }

let printed = Some "Printexc.to_string e"
let eio_io inner = Printf.sprintf "(Eio.Io (%s, _) as e)" inner

let all =
  [ std "Not_found" [] "Not_found" None;
    std "Failure" [ "string" ] "Failure" (Some "s");
    std "Invalid_argument" [ "string" ] "Invalid_argument" (Some "s");
    std "Sys_error" [ "string" ] "Sys_error" (Some "s");
    std "End_of_file" [] "End_of_file" None;
    std "Division_by_zero" [] "Division_by_zero" None;
    ocaml "Unix_error" [ "string"; "string"; "string" ] "Unix.Unix_error" "Unix.Unix_error (e, f, a)" (Some "(Unix.error_message e, f, a)") "unix";
    ocaml "Json_error" [ "string" ] "Yojson.Json_error" "Yojson.Json_error s" (Some "s") "yojson";
    ocaml "Type_error" [ "string" ] "Yojson.Safe.Util.Type_error" "Yojson.Safe.Util.Type_error (s, _)" (Some "s") "yojson";
    ocaml "Eio_timeout" [] "Eio.Time.Timeout" "Eio.Time.Timeout" None "eio";
    ocaml ~eio_sub:true "Fs_not_found" [ "string" ] "Eio.Io" (eio_io "Eio.Fs.E (Eio.Fs.Not_found _)") printed "eio";
    ocaml ~eio_sub:true "Fs_permission_denied" [ "string" ] "Eio.Io" (eio_io "Eio.Fs.E (Eio.Fs.Permission_denied _)") printed "eio";
    ocaml ~eio_sub:true "Fs_already_exists" [ "string" ] "Eio.Io" (eio_io "Eio.Fs.E (Eio.Fs.Already_exists _)") printed "eio";
    ocaml ~eio_sub:true "Net_connection_refused" [ "string" ] "Eio.Io"
      (eio_io "Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused _))") printed "eio";
    ocaml ~eio_sub:true "Net_connection_reset" [ "string" ] "Eio.Io" (eio_io "Eio.Net.E (Eio.Net.Connection_reset _)") printed "eio";
    ocaml ~eio_sub:true "Executable_not_found" [ "string" ] "Eio.Io"
      "Eio.Io (Eio.Process.E (Eio.Process.Executable_not_found m), _)" (Some "m") "eio";
    ocaml "Io" [ "string" ] "Eio.Io" "(Eio.Io _ as e)" printed "eio" ]

let find t = List.find_opt (fun e -> e.tag = t) all
(* aliases of table exceptions (eio/core/exn.ml:11, unixLabels.mli) *)
let aliases = [ ("Eio.Exn.Io", "Eio.Io"); ("UnixLabels.Unix_error", "Unix.Unix_error") ]

let of_exn p =
  let p = Option.value (List.assoc_opt p aliases) ~default:p in
  List.find_opt (fun e -> (e.exn = p || e.exn = "Stdlib." ^ p) && not e.eio_sub) all
let callback_tags = [ "Failure"; "Invalid_argument"; "Division_by_zero"; "Sys_error" ]

let propagating =
  [ "Cancelled"; "Aborted"; "Lock_order"; "Break"; "Stack_overflow"; "Out_of_memory"; "Match_failure"; "Assert_failure";
    "Undefined_recursive_module"; "Exit"; "Finally_raised"; "Multiple" ]
