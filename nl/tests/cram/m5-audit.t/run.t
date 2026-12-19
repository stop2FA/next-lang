`nl audit --refine` is the refinement trust report: one line per `(assume p)`
site (its text), per distinct refined `.nli` item the file uses (its first use, its signature) and
per obligation whose budget ran out (its origin), in span order; exit 0.

  $ nl audit --refine --deterministic --no-cache --format json trust.nl
  {"audit":"refine","kind":"assume","span":{"file":"trust.nl","start":34,"end":50,"line":2,"col":7,"end_line":2,"end_col":23,"path":[0,5,1]},"text":"(assume (> n 0))"}
  {"audit":"refine","kind":"nli","span":{"file":"trust.nl","start":127,"end":139,"line":5,"col":11,"end_line":5,"end_col":23,"path":[1,5,1,1,0]},"text":"(val Array.length : (-> (a : (array e)) {n : int | (= n (alen a))}))"}
  {"audit":"refine","kind":"nli","span":{"file":"trust.nl","start":150,"end":160,"line":5,"col":34,"end_line":5,"end_col":44,"path":[1,5,2,1,0]},"text":"(val Array.get! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e))"}
  {"audit":"refine","kind":"nli","span":{"file":"trust.nl","start":187,"end":198,"line":5,"col":71,"end_line":5,"end_col":82,"path":[1,5,2,2,2,0]},"text":"(val List.length : (-> (l : (list a)) {n : int | (= n (len l))}))"}
  $ nl audit --refine --no-cache --format text trust.nl
  assume (2:7) (assume (> n 0))
  nli (5:11) (val Array.length : (-> (a : (array e)) {n : int | (= n (alen a))}))
  nli (5:34) (val Array.get! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e))
  nli (5:71) (val List.length : (-> (l : (list a)) {n : int | (= n (len l))}))

A budget exhaustion is listed, not reported as a failure:

  $ nl audit --refine --budget 1 --no-cache --format text trust.nl
  assume (2:7) (assume (> n 0))
  timeout (2:31) precondition of argument 2 of /
  nli (5:11) (val Array.length : (-> (a : (array e)) {n : int | (= n (alen a))}))
  nli (5:34) (val Array.get! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e))
  timeout (5:47) precondition of argument 2 of Array.get!
  timeout (5:67) precondition of argument 2 of Array.get!
  nli (5:71) (val List.length : (-> (l : (list a)) {n : int | (= n (len l))}))

Any other error prints `nl check`'s output and exits 1:

  $ nl audit --refine --no-cache --format text unsafe.nl
  unsafe.nl:2:17 error refine/precondition: cannot show (and (<= 0 i) (< i (alen a))) for argument 2 of Array.get!; fails for i=-1, (alen a)=0
    fix: require (and (<= 0 i) (< i (alen a)))
    fix: return Error unless (and (<= 0 i) (< i (alen a)))
    fix: only if the needed fact is not expressible with existing measures
  1 errors, 0 warnings (trust: 1 nli_refined)
  [1]

The summary's `trust` object counts the refined `.nli` items used (`nli_refined`, 10 §2):

  $ nl check --no-cache --format text trust.nl
  0 errors, 0 warnings (trust: 1 assumed, 3 nli_refined)
