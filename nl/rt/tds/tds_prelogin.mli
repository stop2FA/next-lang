(* PRELOGIN message payload (MS-TDS 2.2.6.5). Verified against the 4.1 dump and the 2.2.6.5 text:
   option-header OFFSET and LENGTH are BIG-endian USHORTs (the one big-endian spot besides the packet header);
   UL_VERSION is major, minor, then US_BUILD big-endian. *)

type encryption = [ `Off | `On | `Not_sup | `Req ]

type reply = { version : int * int; encryption : encryption; instance_ok : bool; mars : bool }

val encode : encryption:encryption -> version:int * int -> string
(** Payload (no packet header): VERSION 0x00 (major, minor, build 0, subbuild 0), ENCRYPTION 0x01, INSTOPT 0x02
    (one NUL), THREADID 0x03 (4 zero bytes), MARS 0x04 (0x00), terminator 0xFF; TRACEID/FEDAUTH/NONCE omitted. *)

val decode : string -> (reply, string) result
(** Skips unknown tokens by offset/length; requires the 0xFF terminator and an ENCRYPTION option; [Error] on an
    offset+length outside the payload. [instance_ok] = INSTOPT byte 0x00; [mars] = MARS byte 0x01. *)
