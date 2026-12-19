  $ nl fmt --check messy.nl
  --- a/messy.nl
  +++ b/messy.nl
  @@ -1,3 +1,4 @@
  -(fn   f ((x : int)) : int
  -   (+ x    1))
  +(fn f ((x : int)) : int
  +  (+ x 1))
  +
   (val y : int 2)
  [1]
dune copies cram inputs read-only; make messy.nl writable for nl fmt
  $ chmod u+w messy.nl
  $ nl fmt messy.nl && cat messy.nl
  (fn f ((x : int)) : int
    (+ x 1))
  
  (val y : int 2)
  $ nl fmt --check messy.nl
  $ nl check --deterministic empty.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
