(* TYPE_INFO (MS-TDS 2.2.5.6) writers for RPC parameters, the reader shared with COLMETADATA,
   parameter values (2.2.5.5.1) and the sp_executesql [@params] declaration text. All integers
   little-endian; type bytes per 2.2.5.4.2 (fixed-length), 2.2.5.4.3 (variable-length), 2.2.5.4.4 (PLP). *)

(** {1 Writer side} *)

type sqltype =
  | Bit  (** BITNTYPE 0x68, len 1; [bit] *)
  | Int of [ `I1 | `I2 | `I4 | `I8 ]
      (** INTNTYPE 0x26, len = size; [tinyint] (unsigned) / [smallint] / [int] / [bigint]. The tags name the
          width in bytes with a letter first, since [`1] is not a legal OCaml tag. *)
  | Float of [ `F4 | `F8 ]  (** FLTNTYPE 0x6D, len = size; [real] / [float] *)
  | Decimal of int * int  (** DECIMALNTYPE 0x6A (precision 1..38, scale 0..precision); [decimal(p,s)] *)
  | Nvarchar of int option  (** NVARCHARTYPE 0xE7; [Some n] (1..4000 chars) or [None] = [nvarchar(max)], PLP *)
  | Varchar of int option  (** BIGVARCHARTYPE 0xA7; [Some n] (1..8000 bytes) or [None] = [varchar(max)], PLP *)
  | Guid  (** GUIDTYPE 0x24, len 16; [uniqueidentifier] *)
  | Date  (** DATENTYPE 0x28, no TYPE_VARLEN; [date] *)
  | Datetime2 of int  (** DATETIME2NTYPE 0x2A + scale 0..7; [datetime2(n)] *)
  | Datetimeoffset of int  (** DATETIMEOFFSETNTYPE 0x2B + scale 0..7; [datetimeoffset(n)] *)
  | Varbinary of int option  (** BIGVARBINARYTYPE 0xA5; [Some n] (1..8000 bytes) or [None] = [varbinary(max)], PLP *)
  | Unsupported of string  (** a type nl does not send (e.g. ["xml"]); every writer refuses it *)
(** The closed set of parameter types. *)

type value =
  | Null
  | Bool of bool
  | Int of int64
  | Float of float
  | Decimal of { negative : bool; digits : string; (** unscaled magnitude, ASCII digits *) scale : int }
  | Text of string  (** UTF-8 *)
  | Bytes of string
  | Date of int  (** days from 0001-01-01 *)
  | Datetime2 of { days : int; ticks : int64; scale : int }  (** [ticks] of 10^-scale s since midnight *)
  | Datetimeoffset of { days : int; ticks : int64; scale : int; offset_min : int }
      (** [days]/[ticks] are UTC; [offset_min] in -840..840 *)
  | Guid of string  (** 16 raw bytes in wire order; the caller handles the mixed-endian canonical form *)
(** A parameter value. Accepted pairings: [Bit]/[Bool]; [Int]/[Int] in range ([`I1] is 0..255);
    [Float]/[Float] (finite only); [Decimal]/[Decimal] (value scale <= type scale, rescaled up; digits <=
    precision); [Nvarchar]/[Text] (sent UTF-16LE); [Varchar]/[Text] (transcoded to CP1252, the [default_collation]
    code page; any other character is refused — declare [Nvarchar]); [Varbinary]/[Bytes]; [Guid]/[Guid];
    [Date]/[Date]; [Datetime2]/[Datetime2] and [Datetimeoffset]/[Datetimeoffset] (ticks in range on the value's
    own scale, value scale <= type scale, rescaled up);
    [Null] with every type. *)

val default_collation : string
(** The 5 COLLATION bytes (2.2.5.1.2) sent with [Nvarchar]/[Varchar]: [09 04 D0 00 34] = LCID 0x0409,
    ColFlags fIgnoreCase|fIgnoreKana|fIgnoreWidth, Version 0, SortId 0x34 = SQL_Latin1_General_CP1_CI_AS (the
    us_english install default). The server converts the parameter to the target column's collation. *)

val write_type_info : sqltype -> Buffer.t -> unit
(** Appends the TYPE_INFO for a parameter (2.2.5.6). Raises [Invalid_argument] for [Unsupported] or an
    out-of-range size, precision or scale. *)

val write_value : sqltype -> value -> Buffer.t -> unit
(** Appends the TYPE_VARBYTE value for a parameter of that type. NULL: length byte 0 for the fixed-N types
    (2.2.5.4.3 "the value is 0x00 for NULL instances"), u16 0xFFFF for non-PLP char/binary, PLP_NULL
    0xFFFFFFFFFFFFFFFF for [None] sizes. PLP data (2.2.5.2.3): UNKNOWN_PLP_LEN 0xFFFFFFFFFFFFFFFE, chunks of at
    most [plp_chunk] bytes each prefixed by a u32 length, then the u32 0 terminator. Raises [Invalid_argument]
    on a type/value mismatch or an out-of-range value. *)

val plp_chunk : int
(** 8000: the PLP chunk size the writer uses. *)

val declaration : sqltype -> string
(** The T-SQL type name for the [@params] text: [int]/[smallint]/[tinyint]/[bigint], [bit], [real]/[float],
    [decimal(p,s)], [nvarchar(n)]/[nvarchar(max)], [varchar(n)]/[varchar(max)], [uniqueidentifier], [date],
    [datetime2(n)], [datetimeoffset(n)], [varbinary(n)]/[varbinary(max)]. Raises [Invalid_argument] for
    [Unsupported]. *)

val params_declaration : (string * sqltype) list -> string
(** [name type] pairs joined with [","], e.g. ["@p1 int,@p2 nvarchar(max),@p3 decimal(19,4)"]. Raises
    [Invalid_argument] for a name not matching [@[A-Za-z_][A-Za-z0-9_]*] (it is spliced into T-SQL text). *)

val cp1252_of_utf8 : string -> (string, string) result
(** UTF-8 to CP1252 bytes; [Error] naming the first code point outside CP1252 (or invalid UTF-8). The five
    unassigned bytes 0x81 0x8D 0x8F 0x90 0x9D map to/from U+0081.. of the same value. *)

val utf8_of_cp1252 : string -> string
(** CP1252 bytes to UTF-8 (total; the inverse of [cp1252_of_utf8]). *)

val decimal_len : int -> int
(** The DECIMALN value length for a precision (2.2.5.5.1.6): 1..9 -> 5, 10..19 -> 9, 20..28 -> 13, 29..38 -> 17
    (sign byte + 4/8/12/16-byte magnitude). Raises [Invalid_argument] outside 1..38. *)

val time_len : int -> int
(** Bytes of a time(n) part (2.2.5.5.1.8): scale 0..2 -> 3, 3..4 -> 4, 5..7 -> 5. *)

(** {1 Reader side} *)

type sqltype_info = {
  token : int;  (** the raw TYPE_INFO type byte (2.2.5.4), e.g. 0x26 INTN, 0x6C NUMERICN, 0xE7 NVARCHAR *)
  maxlen : int;
      (** the TYPE_VARLEN as sent (BYTELEN, USHORTLEN 0xFFFF for PLP, or LONGLEN); for fixed-length types the
          implied size (1/2/4/8); for DATEN 3; for TIMEN/DATETIME2N/DATETIMEOFFSETN the value length the scale
          implies (time_len, +3, +5); for XML/UDT 0xFFFF (both are PARTLENTYPE, 2.2.5.4.4; the
          UDT MAX_BYTE_SIZE is read and dropped) *)
  precision : int;  (** DECIMALN/NUMERICN only, else 0 *)
  scale : int;  (** DECIMALN/NUMERICN/TIMEN/DATETIME2N/DATETIMEOFFSETN only, else 0 *)
  collation : string;  (** the 5 raw COLLATION bytes for BIGCHAR/BIGVARCHR/TEXT/NTEXT/NCHAR/NVARCHAR, else "" *)
  plp : bool;  (** the value is a PLP stream: USHORTLEN 0xFFFF on BIGVARCHR/BIGVARBIN/NVARCHAR, XML, UDT *)
}
(** A decoded TYPE_INFO, filled by the COLMETADATA reader and consumed by the value decoders.
    Values follow per [token]: fixed types (INT1 0x30, BIT 0x32, INT2 0x34, INT4 0x38, INT8 0x7F, FLT4 0x3B,
    FLT8 0x3E, MONEY 0x3C, MONEY4 0x7A, DATETIM4 0x3A, DATETIME 0x3D) carry no length prefix; BYTELEN types a u8
    length (0 = NULL); USHORTLEN types a u16 (0xFFFF = NULL) unless [plp]; LONGLEN types (TEXT/NTEXT/IMAGE,
    SSVARIANT) a u32 / TEXTPTR form per 2.2.7.20. For TEXT/NTEXT/IMAGE the COLMETADATA TableName follows the
    TYPE_INFO and is not read here. *)

val read_type_info : Tds_buf.cursor -> sqltype_info
(** Reads one TYPE_INFO (2.2.5.6). Known tokens: the fixed types above; GUID 0x24, INTN 0x26, BITN 0x68,
    DECIMALN 0x6A, NUMERICN 0x6C, FLTN 0x6D, MONEYN 0x6E, DATETIMN 0x6F, DATEN 0x28, TIMEN 0x29, DATETIME2N
    0x2A, DATETIMEOFFSETN 0x2B, BIGVARBIN 0xA5, BIGVARCHR 0xA7, BIGBINARY 0xAD, BIGCHAR 0xAF, NVARCHAR 0xE7,
    NCHAR 0xEF, TEXT 0x23, NTEXT 0x63, IMAGE 0x22, SSVARIANT 0x62, XML 0xF1 (XML_INFO skipped), UDT 0xF0
    (UDT_INFO skipped). Raises [Failure] naming the byte for any other token, on a TIMEN/DATETIME2N/DATETIMEOFFSETN
    scale over 7, and on truncation. *)

val sqltype_of_info : sqltype_info -> sqltype
(** The writer-side type a TYPE_INFO describes ([read_type_info (write_type_info t)] gives back [t] for every
    supported [t]); INT1/INT2/INT4/INT8 map to [Int], FLT4/FLT8 to [Float], BIT to [Bit], NUMERICN to [Decimal];
    every other token to [Unsupported name] (e.g. ["money"], ["xml"]). *)
