Typed catch rows: `(catch Tag…)` on a `.nli` val names the OCaml exceptions the wrapper turns into a closed
error row. io.nli holds five typed rows (table tags, an Eio sub-pattern with `Io`, a path tag), one `(catch)`
and a row on a value taking a function (`Not_found` is not a callback tag).
The summary counts every catch item of the imported user .nli, used or not, absent at 0 (10 §2).

  $ nl check --format text main.nl
  0 errors, 0 warnings (trust: 7 nli_catch)
  $ nl check --deterministic main.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"nli_catch":7},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

Each call prints one exact arm per named exception, Stdlib names qualified, and the closed annotation; `let?`
widens the closed row by a coercion (11 §1.2, §6).

  $ nl emit --format text main.nl
  let port (s : string) : (int, [ `Failure of string | `Not_found ]) result =
    Result.bind
      ((match Sys.getenv s with
        | v -> Ok v
        | exception Stdlib.Not_found -> Error `Not_found
         : (_, [ `Not_found ]) result)
        :> (_, [ `Failure of string | `Not_found ]) result)
      (fun v ->
        Result.bind
          ((match Stdlib.int_of_string v with
            | v -> Ok v
            | exception Stdlib.Failure s -> Error (`Failure s)
             : (_, [ `Failure of string ]) result)
            :> (_, [ `Failure of string | `Not_found ]) result)
          (fun n -> Ok n))
  
  let rm (p : string) : (unit, [ `Unix_error of string * string * string ]) result
      =
    (match Unix.unlink p with
     | v -> Ok v
     | exception Unix.Unix_error (e, f, a) ->
         Error (`Unix_error (Unix.error_message e, f, a))
      : (_, [ `Unix_error of string * string * string ]) result)

The refusals (10 §4), one per item of bad.nli, in check order: `(pure)`; not a function; a malformed
spec (a propagating name, at the spec's span); a row that differs from the specs; a refinement on the whole result;
a path tag's payload that is not a base type; and nli/catch-callback, a callback tag on a value taking a function.

  $ nl check --format text bad.nl
  bad.nli:1:1 error nli/catch-shape: a value that raises is not pure
  bad.nli:2:1 error nli/catch-shape: `b` has a catch row; it must be a function
  bad.nli:3:61 error nli/catch-shape: `(catch …)`: `Stack_overflow` must propagate; it cannot be caught
  bad.nli:4:1 error nli/catch-shape: `d` has a catch row; its result must be written `(result T (| Not_found))`
  bad.nli:5:1 error nli/catch-shape: `e` has a catch row; refine the Ok payload, not the result
  bad.nli:6:1 error nli/catch-callback: `f` takes a function; `Failure` could come from nl code inside it
  bad.nli:7:1 error nli/catch-shape: `g` has a catch row; the payload `(list int)` of `E` must be a base type or an opaque type of this .nli
  7 errors, 0 warnings
  [1]

nl audit --catch lists each catch item once, sorted by .nli then item, `exceptions` paired with `tags` (an Eio
sub-pattern tag prints its pattern). The text form is for people: an Eio pattern holds spaces.

  $ nl audit --catch main.nl
  {"audit":"catch","nli":"io.nli","item":"each","kind":"row","tags":["Not_found"],"exceptions":["Stdlib.Not_found"]}
  {"audit":"catch","nli":"io.nli","item":"first","kind":"option","tags":[],"exceptions":[]}
  {"audit":"catch","nli":"io.nli","item":"getenv","kind":"row","tags":["Not_found"],"exceptions":["Stdlib.Not_found"]}
  {"audit":"catch","nli":"io.nli","item":"pop","kind":"row","tags":["Empty","Not_found"],"exceptions":["Queue.Empty","Stdlib.Not_found"]}
  {"audit":"catch","nli":"io.nli","item":"read","kind":"row","tags":["Fs_not_found","Io"],"exceptions":["Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _)","Eio.Io"]}
  {"audit":"catch","nli":"io.nli","item":"to-int","kind":"row","tags":["Failure"],"exceptions":["Stdlib.Failure"]}
  {"audit":"catch","nli":"io.nli","item":"unlink","kind":"row","tags":["Unix_error"],"exceptions":["Unix.Unix_error"]}
  $ nl audit --catch --format text main.nl
  row io.nli each Not_found=Stdlib.Not_found
  option io.nli first
  row io.nli getenv Not_found=Stdlib.Not_found
  row io.nli pop Empty=Queue.Empty Not_found=Stdlib.Not_found
  row io.nli read Fs_not_found=Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) Io=Eio.Io
  row io.nli to-int Failure=Stdlib.Failure
  row io.nli unlink Unix_error=Unix.Unix_error

On a file with an error the audit prints nl check's output and exits 1.

  $ nl audit --catch --format text bad.nl 2>&1 | tail -n 1
  7 errors, 0 warnings

nl scope lists the catch items under imports.catch (always printed) and counts trust.nli_catch.

  $ nl scope --format text main.nl
  files: main.nl
  target: ocaml
  imports.modules io.nli
  imports.items: 7
  imports.shims io.nli:each
  imports.shims io.nli:first
  imports.shims io.nli:getenv
  imports.shims io.nli:pop
  imports.shims io.nli:read
  imports.shims io.nli:to-int
  imports.shims io.nli:unlink
  imports.catch io.nli:each
  imports.catch io.nli:first
  imports.catch io.nli:getenv
  imports.catch io.nli:pop
  imports.catch io.nli:read
  imports.catch io.nli:to-int
  imports.catch io.nli:unlink
  trust.nli_catch: 7
  tests.fns: 2

Under --target melange every use of an item whose row holds an ocaml-only tag is nli/catch-target; a
both-target tag (`Failure`) is accepted.

  $ nl check --format text --target melange web.nl
  web.nl:3:78 error nli/catch-target: `Unix_error` exists only natively; this file targets melange
  1 errors, 0 warnings (trust: 7 nli_catch)
  [1]
