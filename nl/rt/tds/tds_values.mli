(* one raw column value (the bytes Tds_tokens sliced, PLP chunks already concatenated) to the
   canonical text nl's shared SQL decoders parse -- the text Postgres's text protocol prints for the
   same value. All integers little-endian (2.2.5.5.1.1). This library does not link nl_rt; the grammars are
   matched by construction and by the tests. *)

val decode : Tds_types.sqltype_info -> string option -> (string option, string) result
(** [decode info raw]: [None] (NULL) is [Ok None] for every type. Otherwise, by [info.token] (and the value length
    for the N-types):
    - BIT / BITN (2.2.5.5.1.1): ["true"] / ["false"] ([Sql.to_bool_opt]).
    - INT1 (unsigned 0..255) / INT2 / INT4 / INT8 / INTN: decimal digits with a leading ["-"] ([Sql.to_int_opt]).
    - FLT4 / FLT8 / FLTN (2.2.5.5.1.5): the shortest [Printf.sprintf "%.*g" n] that parses back to the same value,
      n = 1..9 for a 4-byte real (compared after rounding to float32) and 1..17 for a double, as Postgres prints
      float4 / float8: ["0.1"], ["0.3333333333333333"], FLT_MAX ["3.4028235e+38"]; NaN / infinities are
      [Error "non-finite float"] ([Sql.to_float_opt]).
    - DECIMALN / NUMERICN (2.2.5.5.1.6): sign byte (0 negative), 4/8/12/16-byte LE magnitude converted exactly
      (no int64 limit), the point inserted [info.scale] digits from the right with all scale digits kept:
      ["-12.3400"], ["0.0050"], scale 0 has no point; zero never carries a sign ([Decimal.of_sql]).
    - MONEY / MONEY4 / MONEYN (2.2.5.5.1.4): the i64 (high i32, low u32) or i32 over 10^4 as a scale-4 decimal,
      ["-1.0000"].
    - GUID (2.2.5.5.1.7): [XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX] uppercase, the first three groups byte-reversed
      (they are LE on the wire).
    - DATEN (2.2.5.5.1.8): [YYYY-MM-DD] from days since 0001-01-01, proleptic Gregorian ([Time.date_of_sql]).
    - TIMEN(n): [HH:MM:SS.ffffff], exactly 6 fraction digits (a 7th is truncated); [HH:MM:SS] when n = 0.
    - DATETIME2N(n): [YYYY-MM-DD HH:MM:SS.ffffff] (naive, no offset; same fraction rule).
    - DATETIMEOFFSETN(n): [YYYY-MM-DD HH:MM:SS.ffffff+HH:MM] (or [-HH:MM]; [+00:00] for UTC; same fraction
      rule); the wire date/time is UTC and is printed shifted by the offset to local wall time, as SQL Server
      prints it. This is the space-separated, [+-HH:MM]-offset form [Time.instant_of_sql] accepts.
    - DATETIME / DATETIMN(8) (2.2.5.5.1.2): [YYYY-MM-DD HH:MM:SS.fff], days since 1900-01-01 plus 1/300 s ticks
      rounded to milliseconds (ticks * 10 / 3, half up).
    - DATETIM4 / DATETIMN(4): [YYYY-MM-DD HH:MM:00] from u16 days since 1900-01-01 and u16 minutes.
    - NCHAR / NVARCHAR / NTEXT (2.2.5.5.1.3): UTF-16LE to UTF-8.
    - BIGCHAR / BIGVARCHR / TEXT: by [info.collation] (2.2.5.1.2): fUTF8 set -> the bytes as-is once
      validated ([Error "malformed UTF-8"] otherwise); SortId 51..54 or
      183..186 (SQL_*_Cp1_* sort orders), or SortId 0 with an LCID whose primary language is Western European
      (da de en es fi fr is it nl no pt sv) -> CP1252 to UTF-8; anything else is
      [Error "code page: LCID 0x.../SortId ..."].
    - BIGBINARY / BIGVARBIN / IMAGE: [\x] then two lowercase hex digits per byte ([\x] alone
      for an empty value), the text Postgres prints for bytea and the varbinary parameter side
      ([Nl_rt_mssql_values.encode]) accepts.
    - XML: [Error "unsupported: xml"]; SSVARIANT: [Error "unsupported: sql_variant"]; UDT: [Error "unsupported: udt"].
    A value whose length does not fit its type, an out-of-range date/time/offset, or malformed UTF-16 is an
    [Error] naming it. Never raises. *)
