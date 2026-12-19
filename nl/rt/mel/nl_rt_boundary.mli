(** The UTF-8 boundary: an nl [string] under melange holds UTF-8 bytes, one byte per
    JS char code (0-255); a JS string holds UTF-16 code units. Every string crossing to or from JS goes
    through one of these. *)

val of_js : string -> string
(** A JS string to its UTF-8 bytes ([TextEncoder]); a lone surrogate becomes U+FFFD ([ef bf bd]). *)

val to_js : string -> string
(** UTF-8 bytes to a JS string ([TextDecoder], a leading BOM kept); ill-formed bytes become U+FFFD. Each
    char code of [s] is written into a [Uint8Array], so [s] must hold bytes 0-255 (every nl string does: it
    came through {!of_js} or a byte literal); a code unit above 255, from a JS string that bypassed
    {!of_js}, is stored mod 256. That is a contract violation, not a supported input. *)
