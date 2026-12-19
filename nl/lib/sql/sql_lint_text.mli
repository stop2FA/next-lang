(* The statement facts behind lint/sql-status-write (Lint) and sql/status-write (Sql_gen), over
   Sql_text's two lexers. Compiler-only; nothing here is an nl val. *)

type dialect = [ `Pg | `Mssql ]

val set_columns_of : dialect -> string -> string list
(** The columns the set list of the text's first [update] statement assigns, lowercased, quotes and brackets
    unwrapped, the last name of a dotted chain ([t.status] is [status]); [[]] when there is no update. *)

val where_columns_of : dialect -> string -> string list
(** Every name (lowercased, unwrapped) the where clause of that [update] mentions outside a subquery, keywords
    included; a parenthesised [select] or [with] does not count; [[]] when there is no where clause. *)

val status_column : string -> bool
(** [status], or a name ending in [_status] or [-status]. *)

val status_write : dialect -> string -> string option
(** [Some col] when some statement of the text is an [update] whose set list assigns the status column [col] and
    whose where clause (if any) does not mention [col] outside a subquery (anywhere, not only at depth 0). *)

val clip : int -> string -> string
(** At most [n] bytes ([n >= 3]), never splitting a UTF-8 sequence; a clipped string ends in an ellipsis. *)

val status_write_message : string -> string
(** "`update` sets `COL` with no status precondition; add `where COL = …` and treat zero rows as stale": the
    column's own name in both places, each clipped to 30 bytes ([clip]); at most 153 bytes. *)
