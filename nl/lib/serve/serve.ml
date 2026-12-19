(* [nl serve]: the result envelope. *)

(* a JSON line: parses to an object that re-serialises to the very same bytes *)
let json_line l =
  match Yojson.Safe.from_string l with
  | `Assoc _ as v when Yojson.Safe.to_string v = l -> Some v
  | _ -> None
  | exception _ -> None

let envelope ~stdout ~exit =
  let pieces = String.split_on_char '\n' stdout in
  (* the last piece is "" after a trailing newline (dropped), else an unterminated line *)
  let rev = List.rev pieces in
  let unterminated, lines =
    match rev with "" :: rest -> (false, List.rev rest) | _ -> (true, pieces)
  in
  let n = List.length lines in
  let diags = ref [] and results = ref [] and summary = ref None and text = Buffer.create 16 in
  List.iteri
    (fun i l ->
      match json_line l with
      | Some (`Assoc [ ("summary", v) ]) when !summary = None -> summary := Some (Yojson.Safe.to_string v)
      | Some (`Assoc kv) when List.mem_assoc "schema" kv && List.mem_assoc "code" kv -> diags := l :: !diags
      | Some _ -> results := l :: !results
      | None ->
          Buffer.add_string text l;
          if not (unterminated && i = n - 1) then Buffer.add_char text '\n')
    lines;
  let arr r = "[" ^ String.concat "," (List.rev r) ^ "]" in
  Printf.sprintf {|{"diagnostics":%s,"results":%s,"summary":%s,"text":%s,"exit":%d}|} (arr !diags) (arr !results)
    (Option.value !summary ~default:"null")
    (Yojson.Safe.to_string (`String (Buffer.contents text)))
    exit

(* ---- the server ---- *)

type state = { memo : Memo.t }

let create ~cache () = { memo = Memo.create ~enabled:cache () }

(* the CLI's stderr line minus a leading "nl: " ("nl audit: ..." stays whole) *)
let usage_message l =
  let p = "nl: " in
  if String.starts_with ~prefix:p l then String.sub l (String.length p) (String.length l - String.length p) else l

let exit2 = Some (`Assoc [ ("exit", `Int 2) ])

(* A tool request: refuse a write to an open file, else answer from the cache or run it with
   stdout captured and its reads traced. Counting happens only once the request ran or
   hit: a decode failure, a refusal and a [Usage] outcome count nowhere. *)
let tool st meth params : (string, string * Yojson.Safe.t option) result =
  match Params.decode meth params with
  | Error m -> Error (m, None)
  | Ok req -> (
      match List.find_opt Source.is_open (Dispatch.files_written req) with
      | Some f ->
          let what = match req with Dispatch.Check _ -> "apply" | _ -> "fmt" in
          Error (Printf.sprintf "%s is open; %s would overwrite it" f what, None)
      | None -> (
          let key = if Memo.enabled st.memo && Dispatch.cacheable req then Some (Memo.key st.memo req) else None in
          match Option.bind key (Memo.lookup st.memo req) with
          | Some bytes -> Ok bytes
          | None -> (
              (* one [tracing] around the whole run: a nested one would not reach this trace *)
              match Source.tracing (fun () -> Out.capture (fun () -> Dispatch.run req)) with
              | (Dispatch.Exit n, stdout), trace ->
                  let bytes = envelope ~stdout ~exit:n in
                  (match key with
                  | Some k -> Memo.store st.memo req k ~trace ~exit:n bytes
                  | None -> Memo.note_uncached st.memo);
                  Ok bytes
              | (Usage l, _), _ -> Error (usage_message l, exit2))))

let handle st line : string option * [ `Continue | `Stop ] =
  if String.trim line = "" then (None, `Continue)
  else
    match Rpc.decode line with
    | Error (id, e) -> (Some (Rpc.error_line id e), `Continue)
    | Ok { id; meth; params } -> (
        (* every response but -32700/-32600 is for a request; a notification is silent *)
        let respond f = Option.map f id in
        let ok bytes = respond (fun id -> Rpc.result_line id bytes) in
        let err ?data code message = respond (fun id -> Rpc.error_line id { Rpc.code; message; data }) in
        let invalid ?data m = err ?data Rpc.invalid_params m in
        try
          match meth with
          | "shutdown" -> (
              match Params.string_fields meth [] params with
              | Ok _ -> (ok "null", `Stop)
              | Error m -> (invalid m, `Continue))
          | "stats" -> (
              match Params.string_fields meth [] params with
              | Ok _ -> (ok (Yojson.Safe.to_string (Memo.stats st.memo)), `Continue)
              | Error m -> (invalid m, `Continue))
          | "open" | "change" | "close" -> (
              let keys = if meth = "close" then [ "file" ] else [ "file"; "text" ] in
              match Params.string_fields meth keys params with
              | Error m -> (invalid m, `Continue)
              | Ok [ file ] -> Source.remove_overlay file; (ok "null", `Continue)
              | Ok [ file; _ ] when meth = "change" && not (Source.is_open file) ->
                  (invalid (file ^ " is not open"), `Continue)
              | Ok [ file; text ] -> Source.set_overlay file text; (ok "null", `Continue)
              | _ -> assert false)
          | _ when List.mem_assoc meth Params.table -> (
              match tool st meth params with
              | Ok bytes -> (ok bytes, `Continue)
              | Error (m, data) -> (invalid ?data m, `Continue))
          | _ -> (err Rpc.method_not_found ("unknown method " ^ meth), `Continue)
        with e -> (err Rpc.internal_error ("internal error: " ^ Printexc.to_string e), `Continue))

(* process hygiene: the protocol runs on private copies of fds 0 and 1; fd 0 becomes
   /dev/null and fd 1 a copy of fd 2, so no child and no stray print can touch the stream. *)
let closed fd = match Unix.fstat fd with _ -> false | exception Unix.Unix_error (Unix.EBADF, _, _) -> true

let main ~cache () =
  (* a closed standard fd (nl serve <&-) is a clean usage failure, reported on whichever of
     stderr/stdout is open *)
  match List.find_opt (fun (fd, _) -> closed fd) [ (Unix.stdin, "stdin"); (Unix.stdout, "stdout"); (Unix.stderr, "stderr") ] with
  | Some (_, name) ->
      let m = Printf.sprintf "nl: serve: %s is closed\n" name in
      let fd = if closed Unix.stderr then Unix.stdout else Unix.stderr in
      (try ignore (Unix.write_substring fd m 0 (String.length m)) with Unix.Unix_error _ -> ());
      2
  | None ->
      (* a client that hangs up mid-response is EOF, not a signal death *)
      Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
      let inp = Unix.dup ~cloexec:true Unix.stdin and outp = Unix.dup ~cloexec:true Unix.stdout in
      let null = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
      Unix.dup2 ~cloexec:false null Unix.stdin;
      Unix.close null;
      Unix.dup2 ~cloexec:false Unix.stderr Unix.stdout;
      let ic = Unix.in_channel_of_descr inp and oc = Unix.out_channel_of_descr outp in
      set_binary_mode_in ic true;
      set_binary_mode_out oc true;
      let st = create ~cache () in
      let send r =
        try Out_channel.output_string oc r; Out_channel.output_char oc '\n'; Out_channel.flush oc; true
        with Sys_error _ -> false
      in
      let rec loop () =
        match In_channel.input_line ic with
        | None -> 0
        | Some line -> (
            let resp, next = handle st line in
            match (Option.fold ~none:true ~some:send resp, next) with
            | false, _ | _, `Stop -> 0
            | true, `Continue -> loop ())
      in
      let code = loop () in
      (* the stream may be gone: drop anything still buffered silently *)
      (try Out_channel.close oc with Sys_error _ -> ());
      code
