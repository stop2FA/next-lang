(* The column lists nl-sql describe reads back from its catalog queries, kept in the library so they
   are unit-tested. Nothing here connects. *)

val pg_columns : string -> string list
(** The Postgres [string_agg(..., chr(31) ...)] text split at each unit separator ['\031'] ([""] is no column), so a
    [,] inside a name does not split it. *)

val bracketed : string -> string list
(** The MSSQL concatenation of [quotename]d names, [[x]] y][z]] -> ["x] y"; "z"] (a [ ]] ] inside a name is
    doubled); the first byte that does not open a name ends the list, as does a name left open at the end. *)
