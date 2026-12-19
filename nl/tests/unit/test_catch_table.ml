(* the code table Catch_table.all equals the markdown table of
   spec/11 §6, compared literally: the tag and its payload types (the Tag cell), the OCaml pattern, the payload
   build, the library and the targets, row by row in order. [exn] and [eio_sub] are read off the pattern (its head
   path; an [Eio.Io] sub-pattern), as the code defines them. *)
let spec = "spec/11-emission.md"
let header = "| Tag | OCaml pattern | payload built | library | targets |"

let strip_ticks s = String.concat "" (String.split_on_char '`' s)

(* the rows of the table whose header line is [header], as trimmed, de-backticked cells *)
let rows () =
  let path = Filename.concat (Run.repo_root ()) spec in
  let lines = List.map String.trim (String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all)) in
  let rec from = function
    | l :: rest when l = header -> rest
    | _ :: rest -> from rest
    | [] -> failwith ("no catch table in " ^ spec)
  in
  let rec table acc = function
    | l :: rest when String.starts_with ~prefix:"|" l -> table (l :: acc) rest
    | _ -> List.rev acc
  in
  match table [] (from lines) with
  | _sep :: rows ->
      List.map
        (fun l ->
          let cells = String.split_on_char '|' l in
          let cells = List.filteri (fun i _ -> i > 0 && i < List.length cells - 1) cells in
          List.map (fun c -> strip_ticks (String.trim c)) cells)
        rows
  | [] -> failwith "no table"

let none = function "\xe2\x80\x94" -> None | s -> Some s

(* one spec row as an entry, literally *)
let entry = function
  | [ tagcol; pattern; build; library; targets ] ->
      let tag, payload =
        match List.filter (( <> ) "") (String.split_on_char ' ' tagcol) with t :: p -> (t, p) | [] -> failwith "tag"
      in
      let inner =
        let n = String.length pattern in
        if n > 1 && pattern.[0] = '(' && pattern.[n - 1] = ')' then String.sub pattern 1 (n - 2) else pattern
      in
      let exn = match String.index_opt inner ' ' with Some i -> String.sub inner 0 i | None -> inner in
      { Nl.Catch_table.tag; payload; exn; pattern; build = none build; library = none library;
        targets = (match targets with "both" -> Nl.Catch_table.Both | "ocaml" -> Nl.Catch_table.Ocaml | t -> failwith t);
        eio_sub = String.starts_with ~prefix:"Eio.Io (" inner }
  | cells -> failwith ("row: " ^ String.concat "|" cells)

let show (e : Nl.Catch_table.entry) =
  Printf.sprintf "%s [%s] exn=%s pat=%s build=%s lib=%s %s%s" e.tag (String.concat " " e.payload) e.exn e.pattern
    (Option.value ~default:"-" e.build) (Option.value ~default:"-" e.library)
    (match e.targets with Nl.Catch_table.Both -> "both" | Nl.Catch_table.Ocaml -> "ocaml")
    (if e.eio_sub then " sub" else "")

let init () =
  Run.register "catch_table: the code table equals the spec/11 §6 table" (fun () ->
    let want = List.map entry (rows ()) in
    Run.eq ~show:(fun l -> String.concat "\n" (List.map show l)) Nl.Catch_table.all want;
    Run.eq (List.length Nl.Catch_table.all) 17);

  Run.register "catch_table: lookups" (fun () ->
    Run.eq (Option.map (fun (e : Nl.Catch_table.entry) -> e.tag) (Nl.Catch_table.find "Unix_error")) (Some "Unix_error");
    Run.eq (Nl.Catch_table.find "Not-found") None;
    Run.eq (Nl.Catch_table.find "Timeout") None;
    Run.eq (Option.map (fun (e : Nl.Catch_table.entry) -> e.tag) (Nl.Catch_table.of_exn "Eio.Io")) (Some "Io");
    Run.eq (Option.map (fun (e : Nl.Catch_table.entry) -> e.tag) (Nl.Catch_table.of_exn "Stdlib.Failure")) (Some "Failure");
    Run.eq Nl.Catch_table.callback_tags [ "Failure"; "Invalid_argument"; "Division_by_zero"; "Sys_error" ];
    (* every pattern prints after [exception ]: an [as] binding only inside parentheses *)
    List.iter
      (fun (e : Nl.Catch_table.entry) ->
        if Str.string_match (Str.regexp ".* as e") e.pattern 0 && not (String.starts_with ~prefix:"(" e.pattern) then failwith e.tag)
      Nl.Catch_table.all;
    (* a Stdlib exception as printed or canonical; the aliases of table exceptions *)
    let tag p = Option.map (fun (e : Nl.Catch_table.entry) -> e.tag) (Nl.Catch_table.of_exn p) in
    Run.eq (tag "Not_found") (Some "Not_found");
    Run.eq (tag "Stdlib.Not_found") (Some "Not_found");
    Run.eq (tag "Eio.Exn.Io") (Some "Io");
    Run.eq (tag "UnixLabels.Unix_error") (Some "Unix_error");
    Run.eq (tag "Eio.Fs.E") None;
    Run.eq (List.mem "Finally_raised" Nl.Catch_table.propagating && List.mem "Multiple" Nl.Catch_table.propagating) true);

  Run.register "catch_table: the three catch codes are registered" (fun () ->
    List.iter
      (fun (c, ph) ->
        match Nl.Codes.lookup c with
        | p, Nl.Codes.Error, e when p = ph && e <> "" -> ()
        | _ -> failwith c)
      [ ("nli/catch-shape", Nl.Codes.Parse); ("nli/catch-callback", Nl.Codes.Parse); ("nli/catch-target", Nl.Codes.Emit) ])
