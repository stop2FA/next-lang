(* SQLBatch (MS-TDS 2.2.6.7) and the ALL_HEADERS rule (2.2.5.3) shared with RPC requests *)

val all_headers : ?outstanding:int -> int64 -> string
(** ALL_HEADERS with one Transaction Descriptor header (2.2.5.3.2): TotalLength u32 = 22, HeaderLength u32 = 18,
    HeaderType u16 = 0x0002, TransactionDescriptor u64 = the argument (0 in autocommit, else the ENVCHANGE 8
    descriptor), OutstandingRequestCount u32 = [outstanding] (default 1, which 2.2.5.3.2 requires in autocommit;
    the 4.6/4.8 examples carry 0). *)

val encode : ?outstanding:int -> tx:int64 -> string -> string
(** The SQLBatch payload (no packet header, type 0x01): [all_headers ?outstanding tx] then the UTF-8 text as
    UTF-16LE (UNICODESTREAM, no length prefix). Raises [Failure] on invalid UTF-8. *)
