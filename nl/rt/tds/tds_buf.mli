(* little-endian primitive codecs over Buffer / string (MS-TDS 2.2.5); strings are UTF-16LE *)

(** {1 Writers} *)

val w_u8 : Buffer.t -> int -> unit
(** One byte; raises [Invalid_argument] outside 0..255. *)

val w_u16 : Buffer.t -> int -> unit
(** Little-endian, 0..65535. *)

val w_u32 : Buffer.t -> int -> unit
(** Little-endian, 0..2^32-1. *)

val w_u64 : Buffer.t -> int64 -> unit
(** Little-endian, all 64 bits. *)

val w_i32 : Buffer.t -> int -> unit
(** Little-endian two's complement, -2^31..2^31-1. *)

val w_i64 : Buffer.t -> int64 -> unit
(** Little-endian two's complement. *)

val utf16le_of_utf8 : string -> string
(** UTF-8 to UTF-16LE bytes (surrogate pairs for non-BMP); raises [Failure] on invalid UTF-8. *)

val utf8_of_utf16le : string -> string
(** UTF-16LE bytes to UTF-8; raises [Failure] on odd length or an unpaired surrogate. *)

val utf16_length : string -> int
(** Length of a UTF-8 string in UTF-16 code units (the "characters" of B_VARCHAR / US_VARCHAR). *)

val w_b_varchar : Buffer.t -> string -> unit
(** u8 length in UTF-16 code units, then UTF-16LE; raises [Invalid_argument] over 255 units. *)

val w_us_varchar : Buffer.t -> string -> unit
(** u16 length in UTF-16 code units, then UTF-16LE; raises [Invalid_argument] over 65535 units. *)

val w_b_varbyte : Buffer.t -> string -> unit
(** u8 length in bytes, then the bytes; raises [Invalid_argument] over 255. *)

(** {1 Readers} *)

type cursor = { s : string; mutable pos : int }
(** A read position in [s]. *)

val cursor : ?pos:int -> string -> cursor
(** New cursor, default position 0. *)

val remaining : cursor -> int
(** Bytes left. *)

val r_u8 : cursor -> int
(** Reads one byte; every reader raises [Failure] on truncated input. *)

val r_u16 : cursor -> int
(** Little-endian u16. *)

val r_u32 : cursor -> int
(** Little-endian u32. *)

val r_u64 : cursor -> int64
(** Little-endian, all 64 bits. *)

val r_i32 : cursor -> int
(** Little-endian, sign-extended. *)

val r_i64 : cursor -> int64
(** Little-endian two's complement. *)

val r_bytes : cursor -> int -> string
(** Exactly n bytes. *)

val r_b_varchar : cursor -> string
(** B_VARCHAR to UTF-8. *)

val r_us_varchar : cursor -> string
(** US_VARCHAR to UTF-8. *)

val r_b_varbyte : cursor -> string
(** B_VARBYTE. *)
