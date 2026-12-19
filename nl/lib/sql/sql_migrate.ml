(* The pure half of nl-sql migrate (see the .mli). The lexers are Sql_text's; nothing
   migration-specific lives there, since Sql_text holds only the lexer text copied verbatim from
   nl/rt/nl_rt.ml (see sql_text.ml's header). *)

type dialect = Pg | Mssql

type file = { name : string; number : int; bytes : string; sha256 : string }

let sha256_hex s = Digestif.SHA256.(to_hex (digest_string s))

let diag ?(file = "nl_migrations") code msg = Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] msg

(* at most [k] bytes on one line, never cutting a UTF-8 sequence *)
let clip k s =
  let s = String.map (fun c -> if c = '\n' || c = '\r' || c = '\t' then ' ' else c) (String.trim s) in
  if String.length s <= k then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back (k - 3)) ^ "\xe2\x80\xa6"

(* ---- the file set ---- *)

let is_digit c = c >= '0' && c <= '9'
let kebab c = (c >= 'a' && c <= 'z') || is_digit c || c = '-'

let leading_digits b =
  let n = String.length b in
  let rec digits i = if i < n && is_digit b.[i] then digits (i + 1) else i in
  digits 0

(* [^[0-9]{3,18}-[a-z0-9][a-z0-9-]*\.sql$] -> (name, number); 18 digits always fit an int *)
let name_of_basename b =
  let n = String.length b in
  let d = leading_digits b in
  if n > 200 || d < 3 || d > 18 || not (String.ends_with ~suffix:".sql" b) then None
  else
    let stem = String.sub b 0 (n - 4) in
    let m = String.length stem in
    if m < d + 2 || stem.[d] <> '-' || stem.[d + 1] = '-' then None
    else if not (String.for_all kebab (String.sub stem (d + 1) (m - d - 1))) then None
    else Option.map (fun k -> (stem, k)) (int_of_string_opt (String.sub stem 0 d))

let bom = "\xef\xbb\xbf"

let prefix_of name = match String.index_opt name '-' with Some i -> String.sub name 0 i | None -> name

let parse_files inputs =
  let errors = ref [] in
  let err file code msg = errors := diag ~file code msg :: !errors in
  let files =
    List.filter_map
      (fun (base, raw) ->
        match name_of_basename base with
        | None when String.length base > 200 ->
            (* the journal's name column holds 200 *)
            err base "sql/migration-name"
              (Printf.sprintf "`%s`: a migration file name is at most 200 bytes (this one is %d)" (clip 40 base) (String.length base));
            None
        | None when leading_digits base > 18 ->
            (* past 18 digits the number would overflow; timestamp numbering (14 digits) fits *)
            err base "sql/migration-name" (Printf.sprintf "`%s`: the number has more than 18 digits" (clip 40 base));
            None
        | None ->
            err base "sql/migration-name"
              (Printf.sprintf "`%s`: a migration file is NNN-name.sql (three or more digits, a dash, then a-z, 0-9 and dashes)"
                 (clip 40 base));
            None
        | Some (name, number) ->
            let bytes =
              if String.starts_with ~prefix:bom raw then String.sub raw 3 (String.length raw - 3) else raw
            in
            if not (String.is_valid_utf_8 bytes) then (
              err base "sql/migration-encoding" (Printf.sprintf "%s: not UTF-8 (UTF-16? save it as UTF-8)" (clip 40 name));
              None)
            else Some { name; number; bytes; sha256 = sha256_hex bytes })
      inputs
  in
  let files = List.stable_sort (fun a b -> compare a.number b.number) files in
  let rec order = function
    | a :: (b :: _ as rest) ->
        (* one diagnostic per gap, numbers at the files' own digit width (at least 3) *)
        let w = max 3 (String.length (prefix_of a.name)) in
        if a.number = b.number then
          err (b.name ^ ".sql") "sql/migration-order" (Printf.sprintf "two files share the number %s" (clip 40 (prefix_of a.name)))
        else if b.number = a.number + 2 then
          err (b.name ^ ".sql") "sql/migration-order" (Printf.sprintf "no file for number %0*d" w (a.number + 1))
        else if b.number > a.number + 2 then
          err (b.name ^ ".sql") "sql/migration-order"
            (Printf.sprintf "no files for numbers %0*d–%0*d" w (a.number + 1) w (b.number - 1));
        order rest
    | _ -> ()
  in
  order files;
  if !errors = [] then Ok files else Error (List.rev !errors)

(* ---- one token stream for both lexers ---- *)

type tok = W of string | N of string | L | O of string | Open | Close | Semi | X

let of_pg : Sql_text.token -> tok = function
  | Word w -> W w
  | Quoted q -> N q
  | Lit -> L
  | Op "(" -> Open
  | Op ")" -> Close
  | Op ";" -> Semi
  | Op o -> O o
  | Param _ | Positional _ -> X

let of_tsql : Sql_text.tsql_token -> tok = function
  | Tword w -> W w
  | Tname n | Ttemp n -> N n
  | Tlit -> L
  | Top "(" -> Open
  | Top ")" -> Close
  | Top ";" -> Semi
  | Top o -> O o
  | Tgo _ -> Semi
  | Tparam _ | Tsys _ -> X

let toks dialect s =
  match dialect with Pg -> List.map of_pg (Sql_text.tokens s) | Mssql -> List.map of_tsql (Sql_text.tsql_tokens s)

(* the tokens at paren depth 0 (a parenthesised group leaves its Open and Close) *)
let depth0 ts =
  let rec go d acc = function
    | [] -> List.rev acc
    | Open :: r -> go (d + 1) (if d = 0 then Open :: acc else acc) r
    | Close :: r ->
        let d = max 0 (d - 1) in
        go d (if d = 0 then Close :: acc else acc) r
    | t :: r -> go d (if d = 0 then t :: acc else acc) r
  in
  go 0 [] ts

(* ---- splitters ---- *)

(* GO n for n in 2..10, spelled *)
let go_words = [| "two"; "three"; "four"; "five"; "six"; "seven"; "eight"; "nine"; "ten" |]

(* every batch between GO lines, an empty one (whitespace, comments and `;` only) included *)
let pieces_of s =
  let n = String.length s in
  let gos = List.filter_map (function Sql_text.Tgo (o, c) -> Some (o, c) | _ -> None) (Sql_text.tsql_tokens s) in
  match List.find_opt (fun (_, c) -> c <> 1) gos with
  | Some (o, c) ->
      let k = ref (o + 2) in
      while !k < n && (s.[!k] = ' ' || s.[!k] = '\t' || s.[!k] = '\r' || s.[!k] = '\012') do incr k done;
      let e = ref !k in
      while !e < n && is_digit s.[!e] do incr e done;
      let digits = clip 20 (String.sub s !k (!e - !k)) in
      if int_of_string_opt digits = Some 0 then Error (Printf.sprintf "`GO %s` is not a batch separator; write GO alone" digits)
      else
        let times = if c >= 2 && c <= 10 then go_words.(c - 2) else digits in
        Error (Printf.sprintf "`GO %s` repeats are not supported; write the statement %s times or a loop" digits times)
  | None ->
      let line_end o = match String.index_from_opt s o '\n' with Some i -> i + 1 | None -> n in
      let cut a b acc = String.sub s a (b - a) :: acc in
      let start, acc = List.fold_left (fun (a, acc) (o, _) -> (line_end o, cut a o acc)) (0, []) gos in
      (* the text after the last GO is no batch when it holds no token (a file ending in GO) *)
      let last = String.sub s start (n - start) in
      Ok (List.rev (if Sql_text.tsql_tokens last = [] then acc else last :: acc))

(* a batch of `;` alone has no statement, as on Postgres *)
let blank_batch t = List.for_all (fun t -> t = Sql_text.Top ";") (Sql_text.tsql_tokens t)

let batches_of s = Result.map (List.filter (fun t -> not (blank_batch t))) (pieces_of s)

let tsql_batches s = Result.map_error (fun m -> diag ~file:"<migrate>" "sql/migration-batch" m) (batches_of s)

(* the lexer runs to the end of the text inside an unterminated string, quoted name, dollar quote or block
   comment; a word appended after a line end is then swallowed instead of read *)
let eof_word = "nl_migrate_eof"

let open_at_eof dialect s =
  let s = s ^ "\n" ^ eof_word in
  match dialect with
  | Pg -> ( match List.rev (Sql_text.tokens s) with Sql_text.Word w :: _ -> w <> eof_word | _ -> true)
  | Mssql -> ( match List.rev (Sql_text.tsql_tokens s) with Sql_text.Tword w :: _ -> w <> eof_word | _ -> true)

let module_kinds_pg = [ "function"; "procedure"; "trigger"; "view"; "rule" ]

(* create [or replace] [constraint|temp|temporary|recursive] function|procedure|trigger|view|rule *)
let pg_module ts =
  let rec mods = function
    | W ("constraint" | "temp" | "temporary" | "recursive") :: r -> mods r
    | W k :: _ -> List.mem k module_kinds_pg
    | _ -> false
  in
  match ts with W "create" :: W "or" :: W "replace" :: r | W "create" :: r -> mods r | _ -> false

let pg_statements s =
  let n = String.length s in
  let lex a b = Sql_text.tokens (String.sub s a (b - a)) in
  let depth ts =
    List.fold_left (fun d t -> match t with Sql_text.Op "(" -> d + 1 | Op ")" -> d - 1 | _ -> d) 0 ts
  in
  (* inside a begin atomic body of a create function|procedure *)
  let atomic ts =
    let ts' = List.map of_pg ts in
    pg_module ts'
    && List.fold_left (fun b t -> match t with W ("begin" | "case") -> b + 1 | W "end" -> b - 1 | _ -> b) 0 ts' > 0
  in
  let push a b acc =
    let t = String.trim (String.sub s a (b - a)) in
    if Sql_text.tokens t = [] then acc else t :: acc
  in
  let rec from a p acc =
    match if p < n then String.index_from_opt s p ';' else None with
    | None -> List.rev (push a n acc)
    | Some q ->
        let before = lex a q in
        if lex a (q + 1) = before @ [ Sql_text.Op ";" ] && depth before = 0 && not (atomic before) then
          from (q + 1) (q + 1) (push a q acc)
        else from a (q + 1) acc
  in
  from 0 0 []

(* ---- the classifier ---- *)

type kind = [ `Ddl | `Dml | `Mixed | `Module | `Other | `Nontx of string | `Tx_control of string ]

let kind_text : kind -> string = function
  | `Ddl -> "ddl"
  | `Dml -> "dml"
  | `Mixed -> "mixed"
  | `Module -> "module"
  | `Other -> "other"
  | `Nontx s -> "nontx (" ^ s ^ ")"
  | `Tx_control s -> "tx-control (" ^ s ^ ")"

(* what a batch holds: the first DDL phrase, DML word, transaction control, non-transactional statement,
   and the mixing detail *)
type facts = {
  mutable ddl : string option;
  mutable dml : string option;
  mutable tx : string option;
  mutable nontx : string option;
  mutable mix : string option;  (* the refusal's text after "batch K of F " *)
  mutable modul : bool;
}

let fresh () = { ddl = None; dml = None; tx = None; nontx = None; mix = None; modul = false }
let set r v = match r with None -> Some v | s -> s

let phrase w = function W v :: _ -> w ^ " " ^ v | _ -> w

let dml_words = [ "insert"; "update"; "delete"; "merge" ]

(* a DML word that is not a statement: an action of a foreign key (on delete), a trigger or policy event
   (after insert, for update, instead of delete), a row lock (for no key update), an upsert's action
   (do update), a merge arm (then update), a list or a qualified name *)
let not_head = function
  | W ("on" | "for" | "after" | "before" | "of" | "or" | "instead" | "key" | "then" | "do") | O ("," | ".") -> true
  | _ -> false

(* [set <option…> on|off] (set nocount on, set identity_insert dbo.t on, set xact_abort, ansi_nulls on): a
   whole statement, so the word after it starts the next one (T-SQL needs no [;]). The rest after it. *)
let set_option ts =
  (* option words joined by [,] (set xact_abort, ansi_nulls on), each one word; [identity_insert] takes a
     dotted object name and [statistics] a word list. Two words in a row are no option list: set dateformat dmy
     is a whole statement of its own, and the word after it is no option *)
  let rec dotted = function
    | (W _ | N _) :: O "." :: rest -> dotted rest
    | (W _ | N _) :: rest -> onoff rest
    | _ -> None
  and onoff = function W ("on" | "off") :: rest -> Some rest | _ -> None in
  let rec words = function
    | (W _ | N _) :: rest -> after rest
    | _ -> None
  and after = function
    | W ("on" | "off") :: rest -> Some rest
    | O ("," | ".") :: rest -> words rest
    | _ -> None
  in
  match ts with
  | W "set" :: W "identity_insert" :: rest -> dotted rest
  | W "set" :: W "statistics" :: rest -> words rest
  | W "set" :: rest -> words rest
  | _ -> None

(* the depth-0 scan of statements that are not a module body; a grant|revoke|deny permission list (up to
   on|to|from) holds no statement. MSSQL DDL heads are create|alter|drop: truncate and the
   permission statements mix with DML in one batch *)
let scan dialect f ts =
  let rec go prev perms = function
    | [] -> ()
    | Semi :: rest -> go Semi false rest
    | (W ("on" | "to" | "from") as t) :: rest when perms -> go t false rest
    | t :: rest when perms -> go t true rest
    | ts when set_option ts <> None ->
        let rest = Option.get (set_option ts) in
        (* implicit_transactions (and ansi_defaults, which sets it) changes how the runner's own
           begin tran nests, on or off *)
        (if dialect = Mssql then
           let opts = List.filteri (fun i _ -> i < List.length ts - List.length rest) ts in
           match List.find_opt (function W ("implicit_transactions" | "ansi_defaults") -> true | _ -> false) opts with
           | Some (W w) -> f.tx <- set f.tx ("set " ^ w)
           | _ -> ());
        go Semi false rest
    | (W "use" as t) :: rest when dialect = Mssql ->
        (* the session's database, so every later batch and the journal row, would change *)
        f.nontx <- set f.nontx "use";
        go t false rest
    | (W ("grant" | "revoke" | "deny") as t) :: rest -> go t true rest
    | (W "begin" as t) :: W ("tran" | "transaction" | "distributed" as w) :: rest when dialect = Mssql ->
        f.tx <- set f.tx ("begin " ^ w);
        go t false rest
    | (W "save" as t) :: W ("tran" | "transaction" as w) :: rest when dialect = Mssql ->
        f.tx <- set f.tx ("save " ^ w);
        go t false rest
    | (W ("commit" | "rollback" as w) as t) :: rest when dialect = Mssql ->
        f.tx <- set f.tx w;
        go t false rest
    | (W ("create" | "alter" | "drop" as h) as t) :: (W ("database" | "fulltext" as k) :: _ as rest) when dialect = Mssql ->
        f.nontx <- set f.nontx (h ^ " " ^ k);
        f.ddl <- set f.ddl (h ^ " " ^ k);
        go t false rest
    | (W ("backup" | "restore" as w) as t) :: (W ("database" | "log" | "headeronly" | "filelistonly" | "verifyonly" | "labelonly") :: _ as rest)
      when dialect = Mssql ->
        f.nontx <- set f.nontx w;
        go t false rest
    | (W "reconfigure" as t) :: rest when dialect = Mssql && not (match prev with O ("." | ",") | W "select" -> true | _ -> false) ->
        f.nontx <- set f.nontx "reconfigure";
        go t false rest
    | (W ("create" | "alter" | "drop" as w) as t) :: rest ->
        f.ddl <- set f.ddl (phrase w rest);
        go t false rest
    | (W "update" as t) :: (W "statistics" :: _ as rest) -> go t false rest
    | (W w as t) :: rest when List.mem w dml_words && not (not_head prev) ->
        f.dml <- set f.dml w;
        go t false rest
    | t :: rest -> go t false rest
  in
  go Semi false ts

let module_kinds_tsql = [ "procedure"; "proc"; "function"; "trigger"; "view" ]

let tsql_module_head = function
  | W "create" :: W "or" :: W "alter" :: W k :: rest when List.mem k module_kinds_tsql -> Some ("create or alter " ^ k, k, rest)
  | W ("create" | "alter" as h) :: W k :: rest when List.mem k module_kinds_tsql -> Some (h ^ " " ^ k, k, rest)
  | _ -> None

(* a begin ... end body: the tokens after its matching end, or None when it runs to the end *)
let after_block ts =
  let rec block n = function
    | [] -> None
    | W "begin" :: W ("tran" | "transaction" | "distributed" | "dialog" | "conversation") :: r -> block n r
    | W ("begin" | "case") :: r -> block (n + 1) r
    | W "end" :: W "conversation" :: r -> block n r
    (* a body may be begin try … end try begin catch … end catch with no outer begin … end; the
       catch block continues the try block's body, so end try followed by begin catch closes nothing *)
    | W "end" :: W "try" :: W "begin" :: W "catch" :: r -> block n r
    | W "end" :: W ("try" | "catch") :: r -> if n <= 1 then Some r else block (n - 1) r
    | W "end" :: r -> if n <= 1 then Some r else block (n - 1) r
    | _ :: r -> block n r
  in
  block 0 ts

let first_words ts = match List.filter (function W _ -> true | _ -> false) ts with W w :: rest -> phrase w rest | _ -> "a statement"

let tsql_facts batch =
  let f = fresh () in
  let ts = depth0 (toks Mssql batch) in
  let rec lead = function Semi :: r -> lead r | r -> r in
  (match tsql_module_head (lead ts) with
   | Some (head, k, rest) ->
       f.modul <- true;
       let trailing =
         if k = "view" then (
           let g = fresh () in
           scan Mssql g rest;
           match (g.ddl, g.dml, g.tx) with Some w, _, _ | None, Some w, _ | None, None, Some w -> Some w | _ -> None)
         else
           let rec body prev = function
             | [] -> []
             | W "as" :: rest when not (match prev with W ("execute" | "exec") -> true | _ -> false) -> (
                 match rest with
                 | W "begin" :: W ("tran" | "transaction" | "distributed") :: _ -> []
                 | W "begin" :: _ -> (
                     match after_block rest with
                     | Some r -> List.filter (function Semi -> false | _ -> true) r
                     | None -> [])
                 | _ -> [])
             | t :: rest -> body t rest
           in
           match body Semi rest with [] -> None | r -> Some (first_words r)
       in
       Option.iter
         (fun w ->
           f.mix <-
             Some (Printf.sprintf "puts `%s` after `%s`; a module definition must be alone in its batch — split with GO" w head))
         trailing
   | None ->
       scan Mssql f ts;
       let rec later prev perms = function
         | [] -> None
         | (W ("on" | "to" | "from") as t) :: rest when perms -> later (Some t) false rest
         | t :: rest when perms -> later (Some t) true rest
         | (W ("grant" | "revoke" | "deny") as t) :: rest -> later (Some t) true rest
         | t :: rest -> (
             match (prev, tsql_module_head (t :: rest)) with
             | Some _, Some (head, _, _) -> Some head
             | _ -> later (Some t) false rest)
       in
       (match later None false (lead ts) with
        | Some head ->
            f.mix <-
              Some
                (Printf.sprintf "puts `%s` after `%s`; a module definition must be first in its batch — split with GO" head
                   (first_words (lead ts)))
        | None -> ());
       if f.mix = None then
         match (f.ddl, f.dml) with
         | Some d, Some m ->
             f.mix <- Some (Printf.sprintf "mixes `%s` with `%s`; SQL Server compiles a batch as one unit — split with GO" d m)
         | _ -> ());
  f

(* one Postgres statement *)
let pg_statement_facts f st =
  let all = toks Pg st in
  let ts = depth0 all in
  let nontx =
    match ts with
    | W "create" :: W "unique" :: W "index" :: W "concurrently" :: _ | W "create" :: W "index" :: W "concurrently" :: _ ->
        Some "create index concurrently"
    | W "drop" :: W "index" :: W "concurrently" :: _ -> Some "drop index concurrently"
    | W "reindex" :: rest -> (
        if List.mem (W "concurrently") all then Some "reindex concurrently"
        else
          match List.filter (function Open | Close -> false | _ -> true) rest with
          | W ("database" | "system" as k) :: _ -> Some ("reindex " ^ k)
          | _ -> None)
    | W "vacuum" :: _ -> Some "vacuum"
    (* a session setting (set [session] search_path|role|session authorization) outlives the
       file's transaction and redirects the journal row and every later file; set local stays allowed *)
    | W "set" :: (W "session" :: W ("search_path" | "role" as k) :: _ | W ("search_path" | "role" as k) :: _) ->
        Some ("set " ^ k)
    | W "set" :: W "session" :: W "authorization" :: _ -> Some "set session authorization"
    | W ("create" | "drop" as h) :: W ("database" | "tablespace" as k) :: _ -> Some (h ^ " " ^ k)
    | W "alter" :: W "system" :: _ -> Some "alter system"
    | W "alter" :: W "table" :: rest
      when List.mem (W "concurrently") rest
           && (let rec dp = function W "detach" :: W "partition" :: _ -> true | _ :: r -> dp r | [] -> false in
               dp rest) ->
        Some "alter table … detach partition concurrently"
    | W ("create" | "alter" | "drop" as h) :: W "subscription" :: _ -> Some (h ^ " subscription")
    | W "cluster" :: rest -> (
        match List.filter (function Open | Close | W "verbose" -> false | _ -> true) rest with [] -> Some "cluster" | _ -> None)
    | W ("commit" | "rollback" as h) :: W "prepared" :: _ -> Some (h ^ " prepared")
    | W "discard" :: W "all" :: _ -> Some "discard all"
    | W "copy" :: rest ->
        let rec io = function
          | W "from" :: W "stdin" :: _ -> Some "copy … from stdin"
          | W "to" :: W "stdout" :: _ -> Some "copy … to stdout"
          | _ :: r -> io r
          | [] -> None
        in
        io rest
    | _ -> None
  in
  let tx =
    match ts with
    | W ("begin" | "commit" | "end" | "rollback" | "abort" | "savepoint" | "release" as w) :: _ -> Some w
    | W ("start" | "prepare" as w) :: W "transaction" :: _ -> Some (w ^ " transaction")
    | _ -> None
  in
  match (nontx, tx) with
  | Some s, _ -> f.nontx <- set f.nontx s
  | None, Some s -> f.tx <- set f.tx s
  | None, None ->
      if pg_module ts then f.modul <- true
      else
        let g = fresh () in
        scan Pg g ts;
        (match ts with W ("create" | "alter" | "drop" | "truncate" as w) :: rest -> f.ddl <- set f.ddl (phrase w rest) | _ -> ());
        Option.iter (fun m -> f.dml <- set f.dml m) g.dml

let pg_facts text =
  let f = fresh () in
  List.iter (pg_statement_facts f) (pg_statements text);
  f

let kind_of_facts f : kind =
  match (f.tx, f.nontx) with
  | Some s, _ -> `Tx_control s
  | None, Some s -> `Nontx s
  | None, None -> (
      if f.mix <> None then `Mixed
      else
        match (f.ddl, f.modul, f.dml) with
        | None, true, None -> `Module
        | (Some _, _, Some _) | (_, true, Some _) -> `Mixed
        | (Some _, _, None) -> `Ddl
        | None, false, Some _ -> `Dml
        | None, false, None -> `Other)

let batch_kind dialect text = kind_of_facts (match dialect with Pg -> pg_facts text | Mssql -> tsql_facts text)

(* ---- the plan ---- *)

type batch = { text : string; kind : kind }

type plan = { dialect : dialect; files : (file * batch list) list; refusals : Diag.t list }

(* update <t> … where <col> = <literal>, counted per table *)
let literal_updates ts =
  let base n =
    let n = String.lowercase_ascii n in
    let n = if String.length n >= 2 && (n.[0] = '[' || n.[0] = '"') then String.sub n 1 (String.length n - 2) else n in
    n
  in
  let rec target = function
    | W "top" :: Open :: r ->
        let rec close d = function
          | Open :: r -> close (d + 1) r
          | Close :: r -> if d = 0 then r else close (d - 1) r
          | _ :: r -> close d r
          | [] -> []
        in
        target (close 0 r)
    | W "only" :: r -> target r
    | (W n | N n) :: O "." :: r -> ( match target r with Some (t, r) -> Some (t, r) | None -> Some (base n, r))
    | (W n | N n) :: r -> Some (base n, r)
    | _ -> None
  in
  let ends = function
    | Semi | W ("insert" | "update" | "delete" | "merge" | "create" | "alter" | "drop" | "if" | "begin" | "declare" | "exec" | "execute" | "print" | "select") -> true
    | _ -> false
  in
  let rec keyed d = function
    | [] -> false
    | t :: _ when d = 0 && ends t -> false
    | ts when d = 0 && set_option ts <> None -> false
    | Open :: r -> keyed (d + 1) r
    | Close :: r -> keyed (max 0 (d - 1)) r
    | W "where" :: r when d = 0 ->
        let rec col = function
          | (W _ | N _) :: O "." :: r -> col r
          | (W _ | N _) :: O ("=" | "=-" | "=+") :: L :: _ -> true
          | _ -> false
        in
        col r
    | _ :: r -> keyed d r
  in
  let rec go prev d acc = function
    | [] -> acc
    | Open :: r -> go Open (d + 1) acc r
    | Close :: r -> go Close (max 0 (d - 1)) acc r
    | ts when d = 0 && set_option ts <> None -> go Semi d acc (Option.get (set_option ts))
    | (W "update" as t) :: r when d = 0 && not (not_head prev) -> (
        match target r with
        | Some (tbl, after) when keyed 0 after ->
            let c = Option.value (List.assoc_opt tbl acc) ~default:0 in
            go t d ((tbl, c + 1) :: List.remove_assoc tbl acc) r
        | _ -> go t d acc r)
    | t :: r -> go t d acc r
  in
  List.rev (go Semi 0 [] ts)

let backfill_threshold = 20

let plan dialect files =
  let diags = ref [] in
  let add (f : file) code msg = diags := diag ~file:(f.name ^ ".sql") code msg :: !diags in
  let refuse_facts f where facts =
    Option.iter
      (fun s -> add f "sql/migration-tx" (Printf.sprintf "%s: the file controls its own transaction; the runner wraps each file — remove `%s`" (clip 40 f.name) s))
      facts.tx;
    Option.iter
      (fun s ->
        add f "sql/migration-nontx"
          (match s with
           | "use" -> Printf.sprintf "%s: `use` switches databases inside the run; the journal row would be written elsewhere" (clip 40 f.name)
           | s when String.starts_with ~prefix:"set " s ->
               Printf.sprintf "%s: `%s`: a session setting outlives the file's transaction; use `set local`" (clip 40 f.name) s
           | s -> Printf.sprintf "%s: `%s` cannot run inside a transaction; apply it by hand" (clip 40 f.name) s))
      facts.nontx;
    match (dialect, facts.mix) with
    | Mssql, Some m -> add f "sql/migration-mix" (Printf.sprintf "%s %s" where m)
    | _ -> ()
  in
  let per_file (f : file) =
    let empty () = add f "sql/migration-empty" (Printf.sprintf "%s: the file has no statement" (clip 40 f.name)) in
    if open_at_eof dialect f.bytes then (
      add f "sql/migration-lex" (Printf.sprintf "%s: unterminated string or comment at end of file" (clip 40 f.name));
      (f, []))
    else
    let batches =
      match dialect with
      | Pg when pg_statements f.bytes = [] -> empty (); []
      | Pg ->
          let facts = pg_facts f.bytes in
          refuse_facts f "" facts;
          List.iter
            (fun st ->
              let rec enum = function
                | W "add" :: W "value" :: _ -> true
                | _ :: r -> enum r
                | [] -> false
              in
              match depth0 (toks Pg st) with
              | W "alter" :: W "type" :: rest when enum rest ->
                  add f "sql/migration-enum-value"
                    (Printf.sprintf "%s: `alter type … add value`: the new value is usable only from the next migration" (clip 40 f.name))
              | _ -> ())
            (pg_statements f.bytes);
          [ { text = f.bytes; kind = kind_of_facts facts } ]
      | Mssql -> (
          match pieces_of f.bytes with
          | Error m ->
              add f "sql/migration-batch" (clip 40 f.name ^ ": " ^ m);
              []
          | Ok bs when List.for_all blank_batch bs -> empty (); []
          | Ok bs ->
              List.mapi
                (fun i text ->
                  if blank_batch text then
                    add f "sql/migration-empty" (Printf.sprintf "%s: batch %d has no statement" (clip 40 f.name) (i + 1));
                  let facts = tsql_facts text in
                  refuse_facts f (Printf.sprintf "batch %d of %s" (i + 1) (clip 40 f.name)) facts;
                  { text; kind = kind_of_facts facts })
                bs)
    in
    List.iter
      (fun (tbl, c) ->
        if c > backfill_threshold then
          add f "sql/migration-backfill"
            (Printf.sprintf "%s: %d literal-keyed updates of `%s`; backfill from a query, not a snapshot" (clip 40 f.name) c (clip 40 tbl)))
      (literal_updates (toks dialect f.bytes));
    (f, batches)
  in
  let files = List.map per_file files in
  let diags = List.rev !diags in
  ({ dialect; files; refusals = List.filter Diag.is_error diags }, diags)

let plan_text p =
  String.concat ""
    (List.map
       (fun ((f : file), bs) ->
         let n = List.length bs in
         Printf.sprintf "%s  sha256:%s  %d %s%s\n" f.name (String.sub f.sha256 0 12) n
           (if n = 1 then "batch" else "batches")
           (if bs = [] then "" else ": " ^ String.concat ", " (List.map (fun b -> kind_text b.kind) bs)))
       p.files)

(* ---- the journal ---- *)

type value = Text of string | Int of int | Null

type row = { name : string; sha256 : string; env : string; approver : string option; batches : int }

let journal_ddl = function
  | Pg ->
      "create table if not exists nl_migrations (name text primary key, sha256 text not null, env text not null, applied_at timestamptz not null default now(), approver text, batches int not null)"
  | Mssql ->
      "if object_id(N'dbo.nl_migrations') is null create table dbo.nl_migrations (name nvarchar(200) not null primary key, sha256 nvarchar(64) not null, env nvarchar(16) not null, applied_at datetimeoffset not null default sysdatetimeoffset(), approver nvarchar(400) null, batches int not null)"

let journal_exists_query = function
  | Pg -> "select to_regclass('nl_migrations') is not null"
  | Mssql -> "select case when object_id(N'dbo.nl_migrations') is null then 0 else 1 end"

let journal_select = function
  | Pg -> "select name, sha256, env, approver, batches from nl_migrations order by name"
  | Mssql -> "select name, sha256, env, approver, batches from dbo.nl_migrations order by name"

(* on SQL Server the insert first checks that the session is still in the configured database
   (@p6) and inside exactly the runner's transaction; a file's dynamic `use`, `commit` or implicit_transactions
   otherwise lands the row elsewhere or leaves it uncommitted. The throw ends the file's transaction (rolled back,
   reported as "journal insert failed"). Postgres cannot switch databases in a session *)
let journal_guard =
  "if db_name() <> @p6 or @@trancount <> 1 throw 50000, N'nl_migrations: database or transaction changed during apply', 1; "

let journal_insert d ~database (r : row) =
  let values = [ Text r.name; Text r.sha256; Text r.env; (match r.approver with Some a -> Text a | None -> Null); Int r.batches ] in
  match d with
  | Pg -> ("insert into nl_migrations (name, sha256, env, approver, batches) values ($1, $2, $3, $4, $5)", values)
  | Mssql ->
      ( journal_guard ^ "insert into dbo.nl_migrations (name, sha256, env, approver, batches) values (@p1, @p2, @p3, @p4, @p5)",
        values @ [ Text database ] )

(* ---- environment and approval ---- *)

let no_approval () = diag ~file:"<migrate>" "sql/migration-approval" "production migrations need a recorded approval: --approval-env VAR"

let approval ~env ~approval_env ~getenv =
  match approval_env with
  | None -> if env = "prod" then Error (no_approval ()) else Ok None
  | Some var -> (
      match getenv var with
      | Some v when v <> "" -> Ok (Some (Printf.sprintf "%s sha256:%s" var (sha256_hex v)))
      | _ -> Error (diag ~file:"<migrate>" "sql/migration-approval" (Printf.sprintf "%s is unset or empty" (clip 100 var))))

let env_allowed ~env ~under_test =
  if under_test && env <> "test" then Error (diag ~file:"<migrate>" "sql/migration-env" "under nl test only --env test runs")
  else Ok ()

(* ---- apply and status ---- *)

type ops = {
  journal_exists : unit -> (bool, string) result;
  create_journal : unit -> (unit, string) result;
  read_journal : unit -> (row list, string) result;
  with_tx : (unit -> (unit, string) result) -> (unit, string) result;
  exec_batch : string -> (int option, string) result;
  insert_row : row -> (unit, string) result;
}

type report = { applied : string list; skipped : string list }

type state = Applied | Changed of { file : string; recorded : string } | Pending | Late | Missing

type status_report = { journal : bool; entries : (string * state) list }

let failed ?file msg = diag ?file "sql/migration-failed" msg
let op what r = Result.map_error (fun e -> failed (Printf.sprintf "%s: %s" what (clip 100 e))) r
let ( let* ) = Result.bind

let check_env ~env (rows : row list) =
  match List.find_opt (fun (r : row) -> r.env <> env) rows with
  | Some r -> Error (diag "sql/migration-env" (Printf.sprintf "journal says %s; you said %s" (clip 16 r.env) (clip 16 env)))
  | None -> Ok ()

(* the file with CRLF line ends made LF, and with LF made CRLF (a checkout's autocrlf) *)
let crlf_variants s =
  let n = String.length s in
  let b = Buffer.create n in
  String.iteri (fun i c -> if not (c = '\r' && i + 1 < n && s.[i + 1] = '\n') then Buffer.add_char b c) s;
  let lf = Buffer.contents b in
  [ lf; String.concat "\r\n" (String.split_on_char '\n' lf) ]

(* entries for each file and each recorded name with no file *)
let entries plan (rows : row list) =
  let recorded = List.map (fun (r : row) -> (r.name, r)) rows in
  let highest =
    List.fold_left
      (fun acc ((f : file), _) -> if List.mem_assoc f.name recorded then Some f else acc)
      None plan.files
  in
  let files =
    List.map
      (fun ((f : file), _) ->
        match List.assoc_opt f.name recorded with
        | Some r when r.sha256 = f.sha256 -> (f.name, Applied)
        | Some r -> (f.name, Changed { file = f.sha256; recorded = r.sha256 })
        | None -> (
            match highest with Some h when f.number < h.number -> (f.name, Late) | _ -> (f.name, Pending)))
      plan.files
  in
  let names = List.map (fun ((f : file), _) -> f.name) plan.files in
  let missing = List.filter_map (fun (r : row) -> if List.mem r.name names then None else Some (r.name, Missing)) rows in
  (files @ missing, highest)

let plan_files dialect inputs =
  match parse_files inputs with Error ds -> Error ds | Ok files -> Ok (plan dialect files)

let preflight ~mode ~env ~approval_env ~password_env ~getenv ~under_test dialect inputs =
  let one r = Result.map_error (fun d -> [ d ]) r in
  let* approver =
    match mode with
    | `Apply when approval_env = Some password_env ->
        (* the journal would hold the password's unsalted sha256 *)
        Error [ diag ~file:"<migrate>" "sql/migration-approval" "the approval variable must not be the password variable" ]
    | `Apply -> one (approval ~env ~approval_env ~getenv)
    | `Status -> Ok None
  in
  let* () = one (env_allowed ~env ~under_test) in
  let* p, diags = plan_files dialect inputs in
  if p.refusals <> [] then Error diags else Ok (approver, p, diags)

let apply ops ~env ~approver plan =
  let* () = match plan.refusals with d :: _ -> Error d | [] -> Ok () in
  let* () = if env = "prod" && approver = None then Error (no_approval ()) else Ok () in
  let* exists = op "cannot check for the journal" (ops.journal_exists ()) in
  let* () = if exists then Ok () else op "cannot create the journal" (ops.create_journal ()) in
  let* rows = op "cannot read the journal" (ops.read_journal ()) in
  let* () = check_env ~env rows in
  let es, highest = entries plan rows in
  let file_of name = List.find (fun ((f : file), _) -> f.name = name) plan.files in
  let* () =
    match List.find_map (function n, Changed { recorded; _ } -> Some (n, recorded) | _ -> None) es with
    | Some (n, recorded) ->
        let f, _ = file_of n in
        let eol = List.exists (fun v -> sha256_hex v = recorded) (crlf_variants f.bytes) in
        Error
          (diag ~file:(n ^ ".sql") "sql/migration-changed"
             (if eol then Printf.sprintf "%s changed since it was applied (line endings only); restore them or write a new migration" (clip 40 n)
              else Printf.sprintf "%s changed since it was applied; write a new migration" (clip 40 n)))
    | None -> Ok ()
  in
  let* () =
    match List.find_map (function n, Missing -> Some n | _ -> None) es with
    | Some n ->
        Error (diag "sql/migration-missing" (Printf.sprintf "%s is recorded but has no file; pass every migration file" (clip 40 n)))
    | None -> Ok ()
  in
  let* () =
    match (List.find_map (function n, Late -> Some n | _ -> None) es, highest) with
    | Some n, Some h ->
        Error
          (diag ~file:(n ^ ".sql") "sql/migration-order"
             (Printf.sprintf "%s is pending but %s is applied; renumber it after %s" (clip 40 n) (clip 40 h.name) (clip 40 (prefix_of h.name))))
    | _ -> Ok ()
  in
  (* the file's body (its batches, then the journal row) runs inside [ops.with_tx], the runtime's
     [transaction]: it commits on [Ok], rolls back on the body's [Error] and returns that error unchanged; any
     other error is the transaction's own (begin, commit, or the rollback after the body's error) *)
  let run ((f : file), batches) =
    let failure = ref None in
    let fail what e = failure := Some (what, e); Error e in
    let body () =
      let rec go i = function
        | b :: rest -> (
            match ops.exec_batch b.text with Error e -> fail (Printf.sprintf "batch %d failed" i) e | Ok _ -> go (i + 1) rest)
        | [] -> (
            let row = { name = f.name; sha256 = f.sha256; env; approver; batches = List.length batches } in
            match ops.insert_row row with Error e -> fail "journal insert failed" e | Ok () -> Ok ())
      in
      go 1 batches
    in
    let report what e extra =
      let e = clip 100 e in
      let e = if extra <> "" && String.ends_with ~suffix:"." e then String.sub e 0 (String.length e - 1) else e in
      Error (failed ~file:(f.name ^ ".sql") (Printf.sprintf "%s: %s: %s%s" (clip 40 f.name) what e extra))
    in
    match (ops.with_tx body, !failure) with
    | Ok (), None -> Ok ()
    | r, Some (what, be) -> report what be (match r with Error e when e <> be -> " (rollback failed too)" | _ -> "")
    | Error e, None -> report "transaction failed" e ""
  in
  let rec each applied skipped = function
    | [] -> Ok { applied = List.rev applied; skipped = List.rev skipped }
    | (((f : file), _) as fb) :: rest -> (
        match List.assoc_opt f.name es with
        | Some Applied -> each applied (f.name :: skipped) rest
        | _ -> (
            match run fb with Error d -> Error d | Ok () -> each (f.name :: applied) skipped rest))
  in
  each [] [] plan.files

let status ops ~env plan =
  let* exists = op "cannot check for the journal" (ops.journal_exists ()) in
  if not exists then Ok { journal = false; entries = List.map (fun ((f : file), _) -> (f.name, Pending)) plan.files }
  else
    let* rows = op "cannot read the journal" (ops.read_journal ()) in
    let* () = check_env ~env rows in
    Ok { journal = true; entries = fst (entries plan rows) }

let status_text r =
  let pick p = List.filter_map (fun (n, s) -> p n s) r.entries in
  let line label = function [] -> [] | l -> [ label ^ ": " ^ String.concat ", " l ] in
  let short h = String.sub h 0 (min 8 (String.length h)) ^ "…" in
  let applied =
    pick (fun n -> function
      | Applied -> Some (n ^ " (sha ok)")
      | Changed { file; recorded } -> Some (Printf.sprintf "%s (SHA MISMATCH: file %s, recorded %s)" n (short file) (short recorded))
      | _ -> None)
  in
  let pending = pick (fun n -> function Pending -> Some n | _ -> None) in
  let late = pick (fun n -> function Late -> Some (n ^ " (below an applied number; renumber it)") | _ -> None) in
  let missing = pick (fun n -> function Missing -> Some (n ^ " (recorded, no file)") | _ -> None) in
  let lines =
    (if r.journal then [ "applied: " ^ (if applied = [] then "none" else String.concat ", " applied) ]
     else [ "no journal; nothing applied" ])
    @ [ "pending: " ^ (if pending = [] then "none" else String.concat ", " pending) ]
    @ line "late" late @ line "missing" missing
  in
  String.concat "\n" lines ^ "\n"
