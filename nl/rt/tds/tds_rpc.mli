(* RPC requests (MS-TDS 2.2.6.6), sp_executesql with typed parameters *)

type proc = Proc_id of int  (** ProcIDSwitch 0xFFFF + ProcID u16, e.g. 10 = Sp_ExecuteSql *) | Proc_name of string
(** NameLenProcID. *)

type param = { name : string; (** B_VARCHAR, "" = unnamed *) status : int; ty : Tds_types.sqltype; v : Tds_types.value }
(** One ParameterData: [status] is the StatusFlags byte (bit 0 fByRefValue, bit 1 fDefaultValue). *)

val encode_param : param -> (string, string) result
(** ParamMetaData (B_VARCHAR name, StatusFlags, TYPE_INFO) then ParamLenData (TYPE_VARBYTE). [Error] for
    [Unsupported], a type/value mismatch, an out-of-range value or a name over 255 UTF-16 units. *)

val encode : ?outstanding:int -> tx:int64 -> proc -> param list -> (string, string) result
(** An RPCRequest payload (no packet header, type 0x03) with one RPCReqBatch: [Tds_batch.all_headers], NameLenProcID,
    OptionFlags u16 0, then each parameter. *)

val encode_execute_sql :
  tx:int64 -> stmt:string -> params:(string * Tds_types.sqltype * Tds_types.value) list -> (string, string) result
(** [sp_executesql] (ProcID 10): unnamed [@stmt] as nvarchar(max) PLP, then — only when [params] is non-empty —
    unnamed [@params] nvarchar(max) PLP holding [Tds_types.params_declaration], then each [(name, type, value)]
    with StatusFlags 0 and its TYPE_INFO. OutstandingRequestCount 1. *)
