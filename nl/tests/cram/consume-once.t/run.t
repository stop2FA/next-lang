lint/consume-once: 06 §11's stale handle on a phantom typestate that is not once. The second Conn.send
reuses c after the first moved it to a new state: a warning at the stale use, naming the callee, with the
type declared once as the fix.

  $ nl check --format text stale.nl
  stale.nl:18:24 warning lint/consume-once: `c` is used after `Conn.send` moved it to a new state; declare `(type (conn s) once …)` to make reuse an error
    fix: declare the type once, add (borrow c) to `Conn.send` and to its sig val (name the parameter there), or (lint-allow consume-once "reason") on `send-two` or on the type
  0 errors, 1 warnings

The same program with the handle type declared once: the once pass's errors replace the warning (once/reused at
the stale use, once/dropped for the unused c1), and the lint does not fire.

  $ nl check --format text once.nl
  once.nl:17:10 warning once/dropped: `c1` is dropped: no path of its scope consumes it; consume it or bind it to `_`
    fix: consume `c1`, or bind it to `_` to drop it explicitly
  once.nl:18:24 error once/reused: `c` was consumed at 17:24; used again here
    fix: use the value once on each path; a borrowed observer (borrow ..) reads it without consuming it
  1 errors, 1 warnings
  [1]

The type's own (lint-allow consume-once "value type") silences the lint for every value of the type, and the
summary's trust.lint_allowed counts the allow.

  $ nl check --format text allowed.nl
  0 errors, 0 warnings
  $ nl check --deterministic allowed.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":1,"provenance":0},"contracts":{"fns":4,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
