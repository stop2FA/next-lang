(* the 8-byte packet header and message split / reassembly (MS-TDS 2.2.3.1). Length and SPID are
   big-endian; everything else in TDS is little-endian. *)

type ptype = Sql_batch | Rpc | Reply | Attention | Login7 | Prelogin
(** Packet type byte: 0x01, 0x03, 0x04, 0x06, 0x10, 0x12. *)

type header = { ptype : ptype; status : int; length : int; spid : int; packet_id : int }
(** [length] includes the 8 header bytes. *)

val eom : int
(** Status bit 0x01: last packet of the message. *)

val reset_bit : int
(** Status bit 0x08: reset connection state before processing the message. *)

val ptype_to_int : ptype -> int
(** The wire byte. *)

val ptype_of_int : int -> ptype
(** Raises [Failure] on an unknown type byte. *)

val encode_header : header -> string
(** The 8 wire bytes (Window = 0). *)

val decode_header : string -> header
(** Parse 8 bytes; raises [Failure] naming the length when Length < 8, or on an unknown type. *)

val encode_message : ptype -> status:int -> packet_size:int -> string -> string list
(** Split into packets of at most [packet_size] bytes (>= 9), ids from 1 wrapping modulo 256, SPID 0; [status] on
    every packet, EOM added on the last; an empty payload is one header-only packet. *)

val read_message : (int -> string) -> header * string
(** [read n] returns exactly n bytes (raising [End_of_file] on a short read, propagated). Reads packets to the one
    with EOM; returns the first packet's header with the concatenated payloads. A header Length < 8 raises [Failure]
    naming the length. *)
