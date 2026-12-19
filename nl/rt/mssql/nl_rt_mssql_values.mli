(* the pure half of the MSSQL runtime -- a parameter's [Nl_rt.Sql.value] text to the
   [Tds_types.value] its declared [sqltype] takes, and a reply's columns to an [Nl_rt.Sql.row]. No IO. *)

val tds_type : Nl_rt.Sql.sqltype -> (Nl_rt_tds.Tds_types.sqltype, string) result
(** The wire type of a declared type; [Error name] for [Unsupported name]. *)

val encode : Nl_rt.Sql.sqltype -> Nl_rt.Sql.value -> (Nl_rt_tds.Tds_types.value, string) result
(** The value sent for one parameter, checked against its type before anything is sent: [Error why] (at most 160
    bytes; the caller names the parameter: [Decode (Bad_column (name, why))]) for a malformed text, an out-of-range
    value, a text outside CP1252 for [Varchar], a size over the declared one, or an [Unsupported] type. [None] (NULL)
    is the typed NULL of every type. Accepted texts, the ones the nl hooks and [Tds_values] print:
    - [Int w]: an optional ['-'] and decimal digits within the width ([I1] 0..255; [''] is refused);
    - [Float w]: what [float_of_string] reads, finite ([F4] within the float32 range);
    - [Decimal (p, s)]: an optional ['-'], digits, an optional ['.'] and at most [s] fraction digits, at most
      [p - s] integer digits (leading zeros aside);
    - [Bit]: [t f true false 0 1];
    - [Nvarchar]/[Varchar]: UTF-8 ([Varchar] transcoded to CP1252);
    - [Guid]: [XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX] in hex, either case;
    - [Date]: [YYYY-MM-DD], 0001..9999;
    - [Datetime2 n]: [YYYY-MM-DD HH:MM:SS] with an optional fraction ([T] also separates);
    - [Datetimeoffset n]: the same, then [Z], [+HH:MM], [-HH:MM] or [+HH] (as [Instant.t-to-sql] and [Tds_values]
      print), sent as UTC with the offset;
    - [Varbinary]: hex digits, an optional [0x] or [\x] prefix.
    A fraction longer than the declared scale is refused unless the extra digits are zeros. *)

val row : string list -> string option list -> Nl_rt.Sql.row
(** The column names and one row's [Tds_values] texts, in the server's column order. *)

val message : string -> string
(** A server or transport text as an error message (03 §4.10): trailing periods and blanks dropped, then cut to
    at most 160 bytes on a UTF-8 boundary (["..."] marks a cut). *)
