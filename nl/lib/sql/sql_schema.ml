(* the schema snapshot, its JSON and its catalog reads. *)

type column = { cname : string; ctype : string; null : bool; identity : bool }
type key_kind = Pk | Unique | Unique_index
type key = { kname : string option; kind : key_kind; kcols : string list }
type fk = { fname : string option; fcols : string list; ftable : string; frefcols : string list }
type check = { chname : string option; definition : string }
type table = { tname : string; columns : column list; keys : key list; fks : fk list; checks : check list; triggers : string list }
type t = { dialect : string; tables : table list }

let kind_name = function Pk -> "pk" | Unique -> "unique" | Unique_index -> "unique-index"
let lc = String.lowercase_ascii
let find_table t n = List.find_opt (fun x -> lc x.tname = lc n) t.tables
let column tb n = List.find_opt (fun c -> lc c.cname = lc n) tb.columns

let key_on tb cols =
  let cols = List.map lc cols in
  List.find_opt (fun k -> k.kcols <> [] && List.for_all (fun c -> List.mem (lc c) cols) k.kcols) tb.keys

(* ---------- JSON ---------- *)

let name_json = function Some n -> `String n | None -> `Null
let strs l = `List (List.map (fun s -> `String s) l)

(* one line per column, key, fk, check and trigger list, so a diff of two snapshots names the member that moved *)
let rank = function Pk -> 0 | Unique -> 1 | Unique_index -> 2

(* the one order of a snapshot: tables by lowercased name, keys by kind then columns, fks by target then columns,
   whatever order the catalog or a hand edit gave *)
let canonical t =
  let table tb =
    { tb with
      keys = List.sort (fun a b -> compare (rank a.kind, a.kcols, a.kname) (rank b.kind, b.kcols, b.kname)) tb.keys;
      fks = List.sort (fun a b -> compare (a.ftable, a.fcols, a.fname) (b.ftable, b.fcols, b.fname)) tb.fks }
  in
  { t with tables = List.sort (fun a b -> compare (lc a.tname) (lc b.tname)) (List.map table t.tables) }

let to_string t =
  let t = canonical t in
  let b = Buffer.create 4096 in
  let line s = Buffer.add_string b s; Buffer.add_char b '\n' in
  let j x = Yojson.Safe.to_string x in
  let block ind key items last =
    match items with
    | [] -> line (Printf.sprintf "%s%s: []%s" ind (j (`String key)) (if last then "" else ","))
    | _ ->
        line (Printf.sprintf "%s%s: [" ind (j (`String key)));
        List.iteri (fun i x -> line (Printf.sprintf "%s  %s%s" ind (j x) (if i = List.length items - 1 then "" else ","))) items;
        line (Printf.sprintf "%s]%s" ind (if last then "" else ","))
  in
  line "{";
  line "  \"schema\": 1,";
  line (Printf.sprintf "  \"dialect\": %s," (j (`String t.dialect)));
  line "  \"tables\": [";
  List.iteri
    (fun i tb ->
      line "    {";
      line (Printf.sprintf "      \"name\": %s," (j (`String tb.tname)));
      block "      " "columns"
        (List.map (fun c -> `Assoc [ ("name", `String c.cname); ("type", `String c.ctype); ("null", `Bool c.null); ("identity", `Bool c.identity) ]) tb.columns)
        false;
      block "      " "keys" (List.map (fun k -> `Assoc [ ("name", name_json k.kname); ("kind", `String (kind_name k.kind)); ("columns", strs k.kcols) ]) tb.keys) false;
      block "      " "fks"
        (List.map (fun f -> `Assoc [ ("name", name_json f.fname); ("columns", strs f.fcols); ("table", `String f.ftable); ("refcolumns", strs f.frefcols) ]) tb.fks)
        false;
      block "      " "checks" (List.map (fun c -> `Assoc [ ("name", name_json c.chname); ("definition", `String c.definition) ]) tb.checks) false;
      block "      " "exclusions" [] false;
      block "      " "triggers" (List.map (fun n -> `String n) tb.triggers) true;
      line (if i = List.length t.tables - 1 then "    }" else "    },"))
    t.tables;
  line "  ]";
  line "}";
  Buffer.contents b

exception Bad of string

let of_string s =
  let bad m = raise (Bad m) in
  let mem k = function `Assoc l -> (match List.assoc_opt k l with Some v -> v | None -> bad ("missing \"" ^ k ^ "\"")) | _ -> bad ("expected an object with \"" ^ k ^ "\"") in
  let str k j = match mem k j with `String v -> v | _ -> bad ("\"" ^ k ^ "\" is not a string") in
  let bool k j = match mem k j with `Bool v -> v | _ -> bad ("\"" ^ k ^ "\" is not a boolean") in
  let name k j = match mem k j with `String v -> Some v | `Null -> None | _ -> bad ("\"" ^ k ^ "\" is not a string or null") in
  let list k j = match mem k j with `List l -> l | _ -> bad ("\"" ^ k ^ "\" is not a list") in
  let strl k j = List.map (function `String v -> v | _ -> bad ("\"" ^ k ^ "\" holds a non-string")) (list k j) in
  let opt_list k j = match j with `Assoc l when not (List.mem_assoc k l) -> [] | _ -> list k j in
  try
    let j = Yojson.Safe.from_string s in
    (match mem "schema" j with `Int 1 -> () | _ -> bad "\"schema\" is not 1");
    let dialect = str "dialect" j in
    if dialect <> "mssql" && dialect <> "pg" then bad "\"dialect\" is neither mssql nor pg";
    let table tj =
      let tname = str "name" tj in
      let ctx m = raise (Bad (tname ^ ": " ^ m)) in
      try
        { tname;
          columns = List.map (fun c -> { cname = str "name" c; ctype = str "type" c; null = bool "null" c; identity = bool "identity" c }) (list "columns" tj);
          keys =
            List.map
              (fun k ->
                let kind = match str "kind" k with "pk" -> Pk | "unique" -> Unique | "unique-index" -> Unique_index | x -> bad ("key kind " ^ x) in
                { kname = name "name" k; kind; kcols = strl "columns" k })
              (list "keys" tj);
          fks = List.map (fun f -> { fname = name "name" f; fcols = strl "columns" f; ftable = str "table" f; frefcols = strl "refcolumns" f }) (list "fks" tj);
          checks = List.map (fun c -> { chname = name "name" c; definition = str "definition" c }) (opt_list "checks" tj);
          triggers = strl "triggers" tj }
      with Bad m -> ctx m
    in
    Ok { dialect; tables = List.map table (list "tables" j) }
  with
  | Bad m -> Error m
  | Yojson.Json_error m -> Error ("not JSON: " ^ m)

(* ---------- the catalog reads (SQL Server only) ---------- *)

let mssql_texts =
  [ ("tables", "select t.name as tname from sys.tables t where t.is_ms_shipped = 0 order by t.name");
    ( "columns",
      "select t.name as tname, c.name as cname, ty.name as ctype, c.is_nullable as nul, c.is_identity as ident from sys.columns c join sys.tables t on t.object_id = c.object_id join sys.types ty on ty.user_type_id = c.user_type_id where t.is_ms_shipped = 0 order by t.name, c.column_id" );
    ( "keys",
      "select t.name as tname, case when kc.is_system_named = 1 then null else i.name end as kname, case when i.is_primary_key = 1 then 'pk' when i.is_unique_constraint = 1 then 'unique' else 'unique-index' end as kind, i.index_id as kid, c.name as cname from sys.indexes i join sys.tables t on t.object_id = i.object_id join sys.index_columns ic on ic.object_id = i.object_id and ic.index_id = i.index_id join sys.columns c on c.object_id = ic.object_id and c.column_id = ic.column_id left join sys.key_constraints kc on kc.parent_object_id = i.object_id and kc.unique_index_id = i.index_id where i.is_unique = 1 and i.has_filter = 0 and ic.is_included_column = 0 and t.is_ms_shipped = 0 order by t.name, i.index_id, ic.key_ordinal" );
    ( "fks",
      "select t.name as tname, case when fk.is_system_named = 1 then null else fk.name end as fname, fk.object_id as fid, pc.name as cname, rt.name as rtable, rc.name as rcname from sys.foreign_keys fk join sys.foreign_key_columns fkc on fkc.constraint_object_id = fk.object_id join sys.tables t on t.object_id = fk.parent_object_id join sys.columns pc on pc.object_id = fkc.parent_object_id and pc.column_id = fkc.parent_column_id join sys.tables rt on rt.object_id = fk.referenced_object_id join sys.columns rc on rc.object_id = fkc.referenced_object_id and rc.column_id = fkc.referenced_column_id order by t.name, fk.object_id, fkc.constraint_column_id" );
    ( "checks",
      "select t.name as tname, case when k.is_system_named = 1 then null else k.name end as kname, k.definition as definition from sys.check_constraints k join sys.tables t on t.object_id = k.parent_object_id order by t.name, k.definition" );
    ("triggers", "select t.name as tname, g.name as gname from sys.triggers g join sys.tables t on t.object_id = g.parent_id order by t.name, g.name") ]

let catalog_texts = function "mssql" -> mssql_texts | _ -> []

let of_catalog (rows : (string * (string * string option) list list) list) =
  let get n = match List.assoc_opt n rows with Some r -> r | None -> raise (Bad ("no rows for " ^ n)) in
  let cell r k = match List.assoc_opt k r with Some v -> v | None -> raise (Bad ("no column " ^ k)) in
  let req r k = match cell r k with Some v -> v | None -> raise (Bad ("null " ^ k)) in
  let truthy r k = match cell r k with Some ("1" | "true" | "True") -> true | _ -> false in
  let of_t tn l = List.filter (fun r -> req r "tname" = tn) l in
  (* the rows of one key (index id) or one fk (object id), in row order; the groups then sort by content, so a
     rebuilt database (new ids) gives the same snapshot *)
  let group key l =
    let ks = List.sort_uniq compare (List.map key l) in
    List.map (fun k -> List.filter (fun r -> key r = k) l) ks
  in
  try
    let cols = get "columns" and keys = get "keys" and fks = get "fks" and checks = get "checks" and trigs = get "triggers" in
    let tables =
      List.map
        (fun r ->
          let tn = req r "tname" in
          { tname = tn;
            columns = List.map (fun c -> { cname = req c "cname"; ctype = req c "ctype"; null = truthy c "nul"; identity = truthy c "ident" }) (of_t tn cols);
            keys =
              List.map
                (fun g ->
                  let h = List.hd g in
                  let kind = match req h "kind" with "pk" -> Pk | "unique" -> Unique | _ -> Unique_index in
                  { kname = cell h "kname"; kind; kcols = List.map (fun c -> req c "cname") g })
                (group (fun r -> req r "kid") (of_t tn keys))
              |> List.sort (fun a b -> compare (rank a.kind, a.kcols, a.kname) (rank b.kind, b.kcols, b.kname));
            fks =
              List.map
                (fun g ->
                  let h = List.hd g in
                  { fname = cell h "fname"; fcols = List.map (fun c -> req c "cname") g; ftable = req h "rtable"; frefcols = List.map (fun c -> req c "rcname") g })
                (group (fun r -> req r "fid") (of_t tn fks))
              |> List.sort (fun a b -> compare (a.ftable, a.fcols, a.fname) (b.ftable, b.fcols, b.fname));
            checks = List.map (fun c -> { chname = cell c "kname"; definition = req c "definition" }) (of_t tn checks);
            triggers = List.map (fun c -> req c "gname") (of_t tn trigs) })
        (get "tables")
    in
    (* byte order of the lowercased names, whatever the server's collation sorts *)
    Ok { dialect = "mssql"; tables = List.sort (fun a b -> compare (lc a.tname) (lc b.tname)) tables }
  with Bad m -> Error m
