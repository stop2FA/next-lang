(** The https pass: phase [https], run by [Driver.analyse] after the regex pass on every
    file that typed and {!mentions} [Https.origin], [Https.with-header] or [Https.with-secret-header]. It reads [Tast]
    and never rewrites it.

    Argument 1 of each must be a string literal at the call ([Lit (LString s)] after {!Sql_check.unwrap}), else
    [https/non-literal-origin] ([Https.origin]) or [https/non-literal-header] (the two header builders) at the
    argument; one of the three passed as a value (a parameter default included) is the same code at the reference.
    An origin literal is parsed by {!Https_origin.parse}: a refusal is [https/bad-origin] carrying the parser's
    category. A header-name literal is lowercased: not a token is [https/bad-header]; [host], [content-length],
    [transfer-encoding], [connection], [accept-encoding] are [https/owned-header] for both builders, and
    [authorization], [proxy-authorization], [cookie] for [Https.with-header] only, [content-type] and [user-agent] for
    [Https.with-secret-header] only (the client writes each once). Every message is at most 120 bytes. *)

val mentions : Tast.file -> bool
(** Some root expression references [Nl_rt_https.origin_lit], [Nl_rt_https.with_header] or
    [Nl_rt_https.with_secret_header] (a reference, not only an application). *)

val check_file : Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. *)

val is_tchar : char -> bool
(** The RFC 9110 token byte set, the one [Nl_rt_web.Wire.is_tchar] admits. *)
