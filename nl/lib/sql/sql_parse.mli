(** The DML-subset parser of the SQL policy checker: its own lexer, whose literal tokens carry their text
    and byte span (the runtime lexer's [Lit]/[Tlit] carry none and stay untouched in {!Sql_text}), and the T-SQL
    grammar. Total: every statement either parses or is [Unparsed]; no recovery inside a statement. The
    Postgres-only statement forms ([returning], [on conflict], [limit]/[offset], a data-modifying [with]) are
    [Unparsed] with reason ["postgres: not supported"]. *)

type dialect = Mssql | Pg

type span = int * int
(** Byte offsets [start, stop) into the text. *)

type tok =
  | Word of string  (** lowercased *)
  | Name of string  (** a quoted identifier, [[x]] or ["x"], unquoted *)
  | Param of string  (** [@x]: the name as written, without [@] *)
  | Sys of string  (** [@@x], lowercased, without [@@] *)
  | Temp of string  (** [#x] *)
  | Str of string  (** a string literal's value, quotes undoubled *)
  | Num of string
  | Positional of string  (** pg [$n] *)
  | Op of string
  | Go  (** a T-SQL batch separator line *)

type token = { tok : tok; span : span }

val lex : dialect -> string -> token list

val placeholders : dialect -> string -> (string * int * int) list
(** The placeholder list, as {!Sql_text.placeholders} ([Pg]) or {!Sql_text.tsql_placeholders} ([Mssql]) gives it:
    (name, start, stop) of each [@name]; under [Mssql] declared locals and [exec] formals excluded. *)

type lit = LStr of string | LNum of string

type e = { e : e_node; espan : span }

and e_node =
  | Col of string option * string
  | Prm of string  (** lowercased *)
  | Sysv of string
  | Lit of lit
  | Null
  | Star of string option
  | Bin of string * e * e
  | Not of e
  | And of e * e
  | Or of e * e
  | Is_null of e * bool  (** true: [is null] *)
  | In of e * e list * bool  (** true: [not in] *)
  | In_q of e * q * bool
  | Exists of q
  | Like of e * e * bool
  | Between of e * e * e
  | Call of string * e list
  | Case of e option * (e * e) list * e option
  | Cast of e * string
  | Sub of q

and src =
  | Tbl of string * string option
  | Derived of q * string
  | Apply of string * e list * string option * string list

and join = { kind : string; src : src; on : e option }

and item = Assign of string * e | Expr of e * string option

and q = {
  ctes : (string * string list * q) list;
  distinct : bool;
  top : e option;
  items : item list;
  from : (src * join list) option;
  where : e option;
  group : e list;
  having : e option;
  order : e list;
  setop : (string * q) option;
  for_json : bool;
  marks : string list;  (** the tokens the parse drops (`all`, an aggregate's `distinct`, `option`, `asc`/`desc`, `for json` options) *)
  qspan : span;
}

type output = { cols : e list; into : string option; into_cols : string list option }

type st = { st : st_node; sspan : span }

and st_node =
  | Declare of (string * string * e option) list
  | Declare_table of string * (string * string) list
  | Set of string * e
  | Set_option of string list
  | Select of q
  | Insert of string * string list option * [ `Values of e list list | `Query of q ] * output option
  | Update of string * (string * e) list * (src * join list) option * e option * output option
  | Delete of string * (src * join list) option * e option * output option
  | Merge of string * src * e * string list
  | If of e * st * st option
  | Block of st list
  | Try of st list * st list
  | Tx of string
  | Return of e option
  | Throw of e list
  | Exec of string option * string * (string option * e * bool) list  (* bool: marked output *)
  | Proc of string * (string * string * bool) list * st  (* bool: declared output *)
  | Unparsed of { head : string; reason : string }

val parse : dialect -> string -> st list

val sexp : st list -> string
(** A debugging s-expression view of a parse: one statement per line block, spans omitted. *)

val unparsed : st list -> (string * string * span) list
(** Every [Unparsed] statement, nested ones included: (head, reason, span). *)
