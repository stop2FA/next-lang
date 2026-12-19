# nl_rt.tds

A TDS 7.4 client for Microsoft SQL Server (MS-TDS rev 42): dune library `nl_rt_tds`, public name `nl_rt.tds`, package `nl_rt`. Sans-IO codecs plus one Eio connection module. The nl surface over it is the `Mssql` prelude module (runtime `nl_rt.mssql`). Public API: `Tds_conn.connect` / `execute` / `cancel` / `reset` / `set_tx` / `close` / `broken`.

## Module map

| module | what | MS-TDS |
|---|---|---|
| `Tds_buf` | little-endian writers/readers, UTF-16LE, B_VARCHAR / US_VARCHAR | 2.2.5 |
| `Tds_packet` | 8-byte header (BE length/SPID), message split and reassembly | 2.2.3.1 |
| `Tds_prelogin` | PRELOGIN encode/decode (VERSION, ENCRYPTION, INSTOPT, THREADID, MARS) | 2.2.6.5 |
| `Tds_login7` | LOGIN7 encode, SQL authentication, password scramble | 2.2.6.4 |
| `Tds_tls` | TLS inside PRELOGIN packets over `Tls.Engine`; trust modes | 2.2.6.5, 3.2.5.2, 3.2.5.3 |
| `Tds_types` | TYPE_INFO writer/reader, parameter values, `@params` text | 2.2.5.4, 2.2.5.5.1, 2.2.5.6 |
| `Tds_batch` | SQLBatch and ALL_HEADERS | 2.2.6.7, 2.2.5.3 |
| `Tds_rpc` | RPC requests, `sp_executesql` with typed parameters | 2.2.6.6 |
| `Tds_tokens` | server token stream of one reply (COLMETADATA, ROW, NBCROW, DONE*, ENVCHANGE, ERROR, INFO, LOGINACK, ...) | 2.2.7 |
| `Tds_values` | raw column value to canonical text (the text Postgres prints) | 2.2.5.5.1 |
| `Tds_conn` | connection: PRELOGIN, TLS, LOGIN7, requests, attention, reset, client states | 3.2.5 |

## MS-TDS sections used

Document root: https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/

| section | topic |
|---|---|
| 2.2.3.1 / .1.2 | packet header / Status bits (EOM 0x01, RESETCONNECTION 0x08, …SKIPTRAN 0x10) |
| 2.2.6.5 | PRELOGIN (options, ENCRYPTION table, SSL_PAYLOAD) |
| 3.2.5.2 / 3.2.5.3 | client: Sent Initial PRELOGIN / Sent TLS Negotiation state |
| 3.2.5.1 | Sent Initial TLS Negotiation (TDS 8 strict) |
| 2.2.6.4 | LOGIN7 (offsets, password scramble, FeatureExt) |
| 2.2.6.7 / 2.2.5.3 / 2.2.5.3.2 | SQLBatch / ALL_HEADERS / Transaction Descriptor header |
| 2.2.6.6 | RPC Request (ProcIDSwitch, Sp_ExecuteSql = 10, ParamMetaData) |
| 2.2.1.7 / 3.2.5.9 / 4.19.2 | Attention / Sent Attention state / out-of-band example |
| 2.2.5.6 | TYPE_INFO |
| 2.2.5.4.2 / .4.3 / .4.4 | fixed-length / variable-length / PLP types |
| 2.2.5.2.3 | unknown-length (PLP chunk) streams |
| 2.2.5.1.2 | COLLATION (LCID 20b, ColFlags incl. fUTF8, Version 4b, SortId) |
| 2.2.5.5.1.4/.6/.7/.8 | money / decimal / GUID / dates and times |
| 2.2.7.4 / .20 / .15 | COLMETADATA / ROW / NBCROW |
| 2.2.7.6 / .7 / .8 / 2.2.4.3 | DONE / DONEINPROC / DONEPROC / Done+Attention |
| 2.2.7.19 / .18 | RETURNVALUE / RETURNSTATUS |
| 2.2.7.10 / .13 / .9 | ERROR / INFO / ENVCHANGE |
| 2.2.7.14 / .17 / .11 | LOGINACK / ORDER / FEATUREEXTACK |

Worked examples used as fixtures (chapter 4): 4.1 Pre-Login Request, 4.2 Login Request, 4.4 Login Response, 4.6 SQL Batch Client Request, 4.7 SQL Batch Server Response, 4.8 RPC Client Request, 4.9 RPC Server Response, 4.10 Attention Request, 4.19.2. Further sections read: 2.2.4.2 Token Stream, 2.2.4.3, 2.2.5.1.x, 2.2.5.2.x (PLP is 2.2.5.2.3), 2.2.5.4.x, 2.2.5.5.1.1 to .8, 2.2.5.5.3 XML, 2.2.5.5.4 sql_variant, 2.2.7.x tokens.

## Not supported

TDS 8 strict mode (`Strict` answers `Error (Tls _)`), MARS, output parameters and the `Return_value` payload (dropped), federated auth, xml / sql_variant / udt values (binary / varbinary / image columns are read as `\x` and lowercase hex), non-CP1252 code pages, close_notify on close, the `Net` transport (untested), `Fd` with `Ca_bundle`.

## Tests

`nl/tests/unit/test_tds.ml` (group `tds`): fixtures assembled by hand from MS-TDS bytes, sans-IO. `tds_fake.ml` + `test_tds_fake.ml` (group `tds-fake`): an in-process fake server over `Unix.socketpair`. No network, no database: the suite does not exercise a live SQL Server.

## Security

- `Ca_bundle` requires a peer name and refuses to run without one (no host check otherwise); IP hosts go through `?ip`.
- `Fingerprint "sha256:<hex>"` pins the leaf certificate hash and validity dates, with no host-name check.
- `Trust_any` accepts any certificate: tests only.
- TLS 1.2 is pinned.
- `Off` sends ENCRYPT_NOT_SUP and never encrypts; a server that requires encryption is refused (use `Required`).
- `Login_only` sends ENCRYPT_OFF: a server answering OFF gets TLS for LOGIN7 alone, ON or REQ encrypts the whole session, and NOT_SUP is refused (`Tls "server refused encryption; use Off for a clear-text login"`), so the password never travels in clear text.
- Clear-text bytes that arrive behind the server's last TLS handshake flight fail the login (`Tls`), never reaching the session.
- The library seeds the default RNG itself when no generator is installed.
- `Strict` is not supported.
