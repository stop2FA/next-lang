(* SPDX-License-Identifier: MIT *)
(* The grammar of an Https origin literal, [https://host[:port]], written once with the stdlib only.
   The compiler links it as part of the nl library (Https_check); nl/rt/https/dune copies this exact text into
   nl_rt.https (copy_files#), so the check-time and run-time rules cannot drift. A host is LDH labels (1..63 bytes,
   letters, digits, hyphen, no leading or trailing hyphen), at most 253 bytes, letters lowercased in the result; the
   port is 1..65535 (default 443). Refused: any other scheme, userinfo, a path (a lone [/] included), a query, a
   fragment, a trailing dot, an empty label, an IP literal (bracketed v6, and every name whose last label holds no
   letter or starts with 0x/0X, which getaddrinfo would read as IPv4: 2130706433, 127.1, 0x7f.1). The last-label
   letter rule is Domain_name.host's (domain_name.ml host_exn), so a literal admitted here is always a host for the
   runtime too (a.1-2 and 1-2 are refused by both). The error strings
   name a category only, never the literal's bytes. *)

let is_digit c = c >= '0' && c <= '9'
let is_ldh c = (c >= 'a' && c <= 'z') || is_digit c || c = '-'

let host_rule h =
  let n = String.length h in
  if n = 0 then Error "host: empty"
  else if n > 253 then Error "host: longer than 253 bytes"
  else if h.[n - 1] = '.' then Error "host: trailing dot"
  else
    let labels = String.split_on_char '.' h in
    let label l =
      let k = String.length l in
      if k = 0 then Some "host: empty label"
      else if k > 63 then Some "host: label longer than 63 bytes"
      else if not (String.for_all is_ldh l) then Some "host: byte outside letters, digits and hyphen"
      else if l.[0] = '-' || l.[k - 1] = '-' then Some "host: label starts or ends with a hyphen"
      else None
    in
    match List.find_map label labels with
    | Some e -> Error e
    | None ->
        let last = List.nth labels (List.length labels - 1) in
        let hex = String.length last >= 2 && last.[0] = '0' && last.[1] = 'x' in
        let is_letter c = c >= 'a' && c <= 'z' in
        if (not (String.exists is_letter last)) || hex then Error "host: IP literal not allowed" else Ok h

(* the host rule on a host taken apart elsewhere (Https.get-url?'s Uri host), lowercased first;
   [parse] reaches the same rule through it *)
let host_ok h = host_rule (String.lowercase_ascii h)

let port_rule p =
  let n = String.length p in
  if n = 0 || n > 5 || not (String.for_all is_digit p) then Error "port must be 1..65535"
  else
    let v = int_of_string p in
    if v < 1 || v > 65535 then Error "port must be 1..65535" else Ok v

let parse (s : string) : (string * int, string) result =
  let pre = "https://" in
  let lp = String.length pre in
  if String.length s < lp || String.lowercase_ascii (String.sub s 0 lp) <> pre then Error "scheme must be https"
  else
    let rest = String.lowercase_ascii (String.sub s lp (String.length s - lp)) in
    let stop = String.to_seq rest |> Seq.mapi (fun i c -> (i, c)) |> Seq.find (fun (_, c) -> c = '/' || c = '?' || c = '#') in
    let authority = match stop with Some (i, _) -> String.sub rest 0 i | None -> rest in
    if String.contains authority '@' then Error "userinfo not allowed"
    else
      match stop with
      | Some (_, '/') -> Error "path not allowed"
      | Some (_, '?') -> Error "query not allowed"
      | Some _ -> Error "fragment not allowed"
      | None ->
          if String.length authority > 0 && authority.[0] = '[' then Error "host: IP literal not allowed"
          else
            let host, port =
              match String.index_opt authority ':' with
              | Some i -> (String.sub authority 0 i, Some (String.sub authority (i + 1) (String.length authority - i - 1)))
              | None -> (authority, None)
            in
            match host_ok host with
            | Error e -> Error e
            | Ok h -> (
                match port with
                | None -> Ok (h, 443)
                | Some p -> ( match port_rule p with Ok v -> Ok (h, v) | Error e -> Error e))

(* the header-name tables, shared the same way, so Https_check's verdict and the runtime
   builders' refusal cannot drift (test_https_check checks the agreement). [owned_plain]: the client writes them
   itself, refused by both builders; [credential_names]: set only through Https.with-secret-header or
   Https.with-bearer; [plain_only]: singleton fields the client writes once from its own value, so only
   Https.with-header sets them. *)
let owned_plain = [ "host"; "content-length"; "transfer-encoding"; "connection"; "accept-encoding" ]
let credential_names = [ "authorization"; "proxy-authorization"; "cookie" ]
let plain_only = [ "content-type"; "user-agent" ]
