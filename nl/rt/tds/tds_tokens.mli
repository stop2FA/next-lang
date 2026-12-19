(* the server token stream (MS-TDS 2.2.7) of one whole reassembled reply. ROW/NBCROW values are
   sliced by the column's TYPE_INFO (2.2.5.2.3, 2.2.5.4) into raw bytes; Tds_values decodes them. *)

type column = {
  name : string;  (** ColName B_VARCHAR, UTF-8 *)
  typ : Tds_types.sqltype_info;  (** the raw TYPE_INFO (incl. collation, precision, scale, maxlen) *)
  nullable : bool;  (** Flags bit 0x0001 fNullable *)
  flags : int;  (** the COLMETADATA Flags u16 as sent (2.2.7.4) *)
}
(** One COLMETADATA ColumnData (2.2.7.4). *)

type done_ = {
  kind : [ `Done | `Done_in_proc | `Done_proc ];  (** DONE 0xFD / DONEINPROC 0xFF / DONEPROC 0xFE *)
  status : int;  (** Status u16 *)
  cur_cmd : int;  (** CurCmd u16 *)
  count : int64 option;  (** DoneRowCount, [Some] only when Status has DONE_COUNT 0x10 (2.2.7.6) *)
}
(** DONE / DONEINPROC / DONEPROC (2.2.7.6-8): Status u16, CurCmd u16, DoneRowCount u64. *)

type token =
  | Col_metadata of column list  (** 0x81; NoMetaData (count 0xFFFF) is [Col_metadata []] *)
  | Row of string option list  (** 0xD1; raw value bytes per column, [None] for NULL *)
  | Nbc_row of string option list  (** 0xD2; as [Row], NULL columns taken from the null bitmap (2.2.7.15) *)
  | Done of done_
  | Return_value  (** 0xAC; fully consumed, the payload is dropped *)
  | Return_status of int32  (** 0x79 *)
  | Error of msg  (** 0xAA *)
  | Info of msg  (** 0xAB *)
  | Env_change of env  (** 0xE3 *)
  | Login_ack of { version : string; prog : string }
      (** 0xAD; [version] = the TDSVersion DWORD as 8 lowercase hex digits in wire order (["74000004"] for TDS
          7.4); [prog] = ProgName with trailing U+0000 removed. Interface and ProgVersion are dropped. *)
  | Order  (** 0xA9; skipped by its Length *)
  | Feature_ext_ack of (int * string) list  (** 0xAE; (FeatureId, FeatureAckData) up to the 0xFF terminator *)
  | Col_info  (** 0xA5; skipped by its Length *)
  | Tab_name  (** 0xA4; skipped by its Length *)

and msg = { number : int32; state : int; cls : int; text : string; server : string; proc : string; line : int32 }
(** ERROR / INFO (2.2.7.10 / 2.2.7.13): Number, State, Class, MsgText, ServerName, ProcName, LineNumber. *)

and env =
  | Database of string * string  (** type 1: (new, old) *)
  | Packet_size of int  (** type 4: the new value *)
  | Collation of string  (** type 7: the new 5 COLLATION bytes *)
  | Begin_tx of int64  (** type 8: the new 8-byte transaction descriptor (LE) *)
  | Commit_tx of int64  (** type 9: the old descriptor *)
  | Rollback_tx of int64  (** type 10: the old descriptor *)
  | Reset_ack  (** type 18: RESETCONNECTION completion acknowledgement *)
  | Routing  (** type 20: routing data, skipped *)
  | Other of int  (** any other type, skipped by Length *)
(** ENVCHANGE (2.2.7.9): Length u16, Type u8, NewValue, OldValue. *)

val tokens : string -> (token list, string) result
(** Decodes a whole reassembled reply (the packet payloads concatenated, headers removed). Never raises:
    an unknown token byte is [Error "token 0xNN unknown"]; a short stream is [Error "truncated ..."]; a ROW or
    NBCROW before any COLMETADATA, an unknown TYPE_INFO, an encrypted column (fEncrypted 0x0800, never
    negotiated) or a PLP whose chunks disagree with its stated length is an [Error] naming it. *)

val final_count : token list -> int64 option
(** The count of the LAST [`Done] / [`Done_in_proc] carrying one; DONEPROC counts are excluded (no
    fake count, so a reply without a count-bearing DONE/DONEINPROC is [None]). *)

val done_more : done_ -> bool
(** Status 0x01 DONE_MORE: more results follow. *)

val done_error : done_ -> bool
(** Status 0x02 DONE_ERROR. *)

val done_attn : done_ -> bool
(** Status 0x20 DONE_ATTN: the server acknowledges an ATTENTION. *)
