(* LOGIN7 message payload (MS-TDS 2.2.6.4), SQL authentication only. All integers little-endian
   (checked against the 4.2 dump), strings UTF-16LE, offsets from the message start, lengths in UTF-16 units. *)

type login = {
  hostname : string;
  username : string;
  password : string;
  appname : string;
  servername : string;
  database : string;
  packet_size : int;  (** the size requested in the record *)
  read_only_intent : bool;
  client_lcid : int;
}

val scramble : string -> string
(** Password bytes (already UTF-16LE): per byte swap nibbles then XOR 0xA5 (2.2.6.4 ibPassword). *)

val encode : login -> string
(** The LOGIN7 payload (no packet header). TDSVersion 0x74000004; ClientProgVer 0x07000000; ClientPID 0;
    ConnectionID 0. OptionFlags1 0xE0 = fUseDB USE_DB_ON 0x20 | fDatabase INIT_DB_FATAL 0x40 | fSetLang SET_LANG_ON 0x80; fByteOrder
    ORDER_X86, fChar CHARSET_ASCII, fFloat FLOAT_IEEE_754 and fDumpLoad all 0 (as in the 4.2 example). OptionFlags2 0x03 =
    fLanguage INIT_LANG_FATAL 0x01 (login fails if us_english is missing, so the pin holds) | fODBC ODBC_ON 0x02;
    fTranBoundary, fUserType, fIntSecurity 0 (SQL auth). TypeFlags = 0x20 when [read_only_intent] (fReadOnlyIntent,
    bit 5), fSQLType/fOLEDB 0. OptionFlags3 0x18 = fUnknownCollationHandling 0x08 | fExtension 0x10 (ibExtension
    points at a DWORD holding the FeatureExt offset; FeatureExt = UTF8_SUPPORT 0x0A, length 1, data 0x01, then
    0xFF). ClientTimeZone 0; ClientLCID = [client_lcid]; CltIntName "nl_rt.tds"; Language "us_english"; ClientID 6
    zero bytes; SSPI, AtchDBFile, ChangePassword empty; cbSSPILong 0. Data order: host, user, password, app, server,
    extension DWORD, CltIntName, language, database, FeatureExt. Raises [Invalid_argument] when a field exceeds the
    65535-unit limit or the message exceeds 65535 bytes before FeatureExt. *)
