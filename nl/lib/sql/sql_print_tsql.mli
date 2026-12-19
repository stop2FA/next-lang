(** The T-SQL printer of the scoped tree. A renderer of the tree: one text per principal case, deterministic; the scoping is the tree's.
    It re-asserts what the tree guarantees (every bracketed name [A-Za-z_][A-Za-z0-9_]* of at most 128 characters, every
    placeholder too with its @ and distinct ignoring case, integer
    literals decimal digits, bytes 0x20-0x7E or LF): a failed assertion raises {!Sql_build_tree.Internal}, a bug in nl,
    never a diagnostic. No string literal, no comment, no [N''] is ever printed: a [(text ..)] constant is [@k<N>]. *)

type tsqltype = Int of [ `I1 | `I2 | `I4 | `I8 ] | Bit | Nvarchar | Varchar | Varbinary
type ctor = Read_query | Write_query | Batch_query

type printed = {
  case : Sql_build_tree.principal;
  text : string;  (** the printed layout *)
  ctor : ctor;  (** [Write_query]: one counted update or delete; [Batch_query]: an insert or steps *)
  params : (string * tsqltype * [ `Param of string | `Const of string | `Principal of string ]) list;
      (** placeholder without [@], declared type, the value's source: a params field (nl name), a constant's text,
          or a principal field (the policy placeholder without [@]; ["target"] for Staff-as's target); in order of
          first appearance in [text], each once *)
  rows : (string * Sql_build.nty) list;
      (** the row's fields, [] for none; a batch with no returned identity: [c1 .. cn], each [int] not null,
          the rows step i affected ([@@rowcount] right after it); no row at all when the batch was skipped *)
}

val print : Sql_build_tree.query -> printed list
(** one per text of the query, in its order. A renderer of the tree alone: it reads no policy, snapshot or
    principal clause, and refuses ({!Sql_build_tree.Internal}) a tree that fails {!Sql_build_tree.scoped_ok}. *)

val bracket : string -> string
(** ["[x]"] for a name matching [A-Za-z_][A-Za-z0-9_]*, else {!Sql_build_tree.Internal}: every bracketed name of a
    text goes through it *)

val check_bytes : string -> unit
(** {!Sql_build_tree.Internal} unless every byte is 0x20-0x7E or LF: every printed text goes through it *)

val tsqltype : Sql_build.nty -> tsqltype
(** character: [Nvarchar] (nchar, nvarchar) or [Varchar] (char, varchar), always max; integer by width;
    bit; binary [Varbinary] (max); a date/time type is {!Sql_build_tree.Internal} (no such parameter) *)

val sqltype_sexp : tsqltype -> string
(** ["(Sql.Nvarchar None)"], ["(Sql.Int Sql.I4)"], ["Sql.Bit"], .. *)

val type_text : tsqltype -> string
(** as [Sql_policy.sqltype_text] spells it: ["nvarchar(max)"], ["int"], ["bit"], ["varbinary(max)"], the
    form of a declared parameter type in [Sql_policy]'s [pfull] *)
