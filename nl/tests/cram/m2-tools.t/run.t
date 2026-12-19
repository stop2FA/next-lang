nl type --node PATH (10 §3): the type at a source path and the locals in scope, innermost first.
Paths are source coordinates: [1,5,2,1] is form 1, child 5 (the match), arm 2, its body.

  $ nl type --format json --deterministic --node 1,5,2,1 shape.nl
  {"path":[1,5,2,1],"type":"float","env":[{"name":"r","type":"float"},{"name":"s","type":"shape"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format json --deterministic --node 1,5,1 shape.nl
  {"path":[1,5,1],"type":"shape","env":[{"name":"s","type":"shape"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format json --deterministic --node 0,5,2,1 pairs.nl
  {"path":[0,5,2,1],"type":"(tuple b a)","env":[{"name":"y","type":"b"},{"name":"x","type":"a"},{"name":"p","type":"(tuple a b)"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format json --deterministic --node 2,5,1,1,1,0 pairs.nl
  {"path":[2,5,1,1,1,0],"type":"(-> (-> int int int) int (list int) int)","env":[{"name":"n","type":"int"},{"name":"xs","type":"(list int)"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format text --node 2,5,2 pairs.nl
  int
    total : int
    n : int
    xs : (list int)

Forms after a defmacro keep their source index: counter.nl's form 3 is make.

  $ nl type --format json --deterministic --node 3,5 counter.nl
  {"path":[3,5],"type":"t","env":[{"name":"n","type":"int"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":3,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format json --deterministic --node 4,5 counter.nl
  {"path":[4,5],"type":"int","env":[{"name":"c","type":"t"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":3,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format json --deterministic --node 1,5,1 after-macro.nl
  {"path":[1,5,1],"type":"int","env":[{"name":"n","type":"int"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

A path that does not address an expression is a usage error (exit 2); a file that does not
check reports its diagnostics instead.

  $ nl type --format json --node 1,2 shape.nl
  nl: --node 1,2: no expression at that path
  [2]
  $ nl type --format json --node 7 shape.nl
  nl: --node 7: no expression at that path
  [2]
  $ nl type --format json --node x shape.nl
  nl: bad --node path "x" (expected comma-separated integers)
  [2]
  $ nl type --format json --deterministic --node 0,5 broken.nl
  {"schema":1,"code":"type/unbound","severity":"error","message":"unbound name g","explanation":"Every name must be bound by a definition, a pattern, a parameter or the prelude before it is used; this one is bound nowhere in scope.","span":{"file":"broken.nl","start":25,"end":26,"line":1,"col":26,"end_line":1,"end_col":27,"path":[0,5,0]},"env":[{"name":"n","type":"int"}],"fixes":[{"title":"define g or open the module that provides it","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/unbound","see":[]},"root_cause_id":"034f64"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

nl sig (10 §3): a file's exported items; with a file sig, only the sig's items, in sig order.

  $ nl sig --format json --deterministic pairs.nl
  {"module":"Pairs","examples":[],"items":[{"name":"swap","kind":"val","type":"(-> (tuple a b) (tuple b a))","examples":[]},{"name":"limit","kind":"val","type":"int","examples":[]},{"name":"sum-to","kind":"val","type":"(-> (list int) int)","examples":[]}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl sig --format json --deterministic counter.nl
  {"module":"Counter","examples":[],"items":[{"name":"t","kind":"type","type":"(type t)","examples":[]},{"name":"make","kind":"val","type":"(-> int t)","examples":[]},{"name":"get","kind":"val","type":"(-> t int)","examples":[]},{"name":"twice","kind":"macro","type":"(twice f x)","examples":["(twice f x)"]}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":3,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl sig --format text counter.nl
  type t : (type t)
  val make : (-> int t)
  val get : (-> t int)
  macro twice : (twice f x)
  $ nl sig --format json --deterministic named-sig.nl | grep -o '"module":"[A-Za-z_]*"'
  "module":"Named_sig"
  $ nl sig --format json --deterministic Eio
  {"module":"Eio","examples":[],"items":[{"name":"env","kind":"type","type":"(type env)","examples":[]},{"name":"sw","kind":"type","type":"(type sw)","examples":[]},{"name":"net","kind":"type","type":"(type net)","examples":[]},{"name":"clock","kind":"type","type":"(type clock)","examples":[]},{"name":"source","kind":"type","type":"(type source)","examples":[]},{"name":"sink","kind":"type","type":"(type sink)","examples":[]},{"name":"flow","kind":"type","type":"(type flow)","examples":[]},{"name":"socket","kind":"type","type":"(type socket)","examples":[]},{"name":"buf-read","kind":"type","type":"(type buf-read)","examples":[]},{"name":"Stdenv","kind":"module","type":"(sig (val stdout : (-> Eio.env Eio.sink)) (val stderr : (-> Eio.env Eio.sink)) (val getenv? : (-> Eio.env string (option string))) (val exit : (-> Eio.env int unit)) (val stdin : (-> Eio.env Eio.source)) (val net : (-> Eio.env Eio.net)) (val clock : (-> Eio.env Eio.clock)) (val mono-clock : (-> Eio.env Eio.mono)) (val local-zone? : (-> Eio.env (option (Tz.t Tz.local)))) (val fs : (-> Eio.env Eio.path)) (val cwd : (-> Eio.env Eio.path)) (val temp-dir : (-> Eio.env Eio.path)) (val process-mgr : (-> Eio.env Eio.mgr)))","examples":[]},{"name":"Flow","kind":"module","type":"(sig (val copy_string : (-> string Eio.sink unit)) (val write : (-> Eio.flow string unit)) (val read-all : (-> Eio.flow string)) (val read-source : (-> Eio.source string)) (val shutdown-send : (-> Eio.flow unit)) (val close : (-> Eio.flow unit)) (val to-sink : (-> Eio.flow Eio.sink)) (val read-some : (-> Eio.source (~max : {n : int | (and (> n 0) (<= n 16777216))}) (result (option string) Eio.Path.fs-error))) (val read-exact : (-> Eio.source (~len : {n : int | (and (> n 0) (<= n 16777216))}) (result (option string) Eio.Path.fs-error))))","examples":[]},{"name":"Switch","kind":"module","type":"(sig (val run : (-> (-> Eio.sw a) a)))","examples":[]},{"name":"Net","kind":"module","type":"(sig (val listen : (-> Eio.sw Eio.net string int Eio.socket)) (val accept : (-> Eio.sw Eio.socket (tuple Eio.flow string))) (val connect : (-> Eio.sw Eio.net string int Eio.flow)))","examples":[]},{"name":"Buf_read","kind":"module","type":"(sig (val of-flow : (-> Eio.flow Eio.buf-read)) (val line? : (-> Eio.buf-read (option string))))","examples":[]},{"name":"Time","kind":"module","type":"(sig (val sleep : (-> Eio.clock float unit)) (val now : (-> Eio.clock float)))","examples":[]},{"name":"mono","kind":"type","type":"(type mono)","examples":[]},{"name":"Mono","kind":"module","type":"(sig (type stamp) (val now : (-> Eio.mono Eio.Mono.stamp)) (val sleep : (-> Eio.mono Duration.t unit)) (val since : (-> (now : Eio.Mono.stamp) (start : Eio.Mono.stamp) Duration.t)) (val add : (-> Eio.Mono.stamp Duration.t Eio.Mono.stamp)) (val before? : (-> Eio.Mono.stamp Eio.Mono.stamp bool)) (val to-stamp : (-> Eio.Mono.stamp Bounded.stamp)))","examples":[]},{"name":"Clock","kind":"module","type":"(sig (val now : (-> Eio.clock Instant.t)) (val sleep : (-> Eio.clock Duration.t unit)) (val sleep-until : (-> Eio.clock Instant.t unit)) (val with-timeout? : (-> Eio.clock Duration.t (-> unit a) (option a))))","examples":[]},{"name":"Fiber","kind":"module","type":"(sig (val both : (-> (-> unit unit) (-> unit unit) unit)) (val all : (-> (list (-> unit unit)) unit)) (val map : (-> (?max_fibers : {n : int | (> n 0)}) (-> a b) (list a) (list b))) (val fork : (-> Eio.sw (-> unit unit) unit)))","examples":[]},{"name":"path","kind":"type","type":"(type path)","examples":[]},{"name":"Path","kind":"module","type":"(sig (val join : (-> Eio.path string Eio.path)) (val split? : (-> Eio.path (option (tuple Eio.path string)))) (val native : (-> Eio.path (option string))) (val load? : (-> Eio.path (option string))) (val open-dir? : (-> Eio.sw Eio.path (option Eio.path))) (type read-error (| Too-large Absent (Unreadable string))) (val load-max : (-> Eio.path (~max : {n : int | (> n 0)}) (result string Eio.Path.read-error))) (val read-range : (-> Eio.path (~offset : {n : int | (>= n 0)}) (~len : {n : int | (and (> n 0) (<= n 16777216))}) (result string Eio.Path.read-error))) (val save : (-> Eio.path string (result unit string))) (val append : (-> Eio.path string (result unit string))) (val mtime? : (-> Eio.path (option float))) (type fs-error (| No-entry Not-dir (Denied string) (Outside string) (Errno string) (Unexpected string))) (val load : (-> Eio.path (result string Eio.Path.fs-error))) (val mtime : (-> Eio.path (result float Eio.Path.fs-error))) (val modified : (-> Eio.path (result Instant.t Eio.Path.fs-error))) (val realpath : (-> Eio.path (result string Eio.Path.fs-error))) (val under? : (-> Eio.path string (option Eio.path))) (val temp-file : (-> Eio.path (~prefix : string) (~suffix : string) (result Eio.path Eio.Path.fs-error))) (val unlink : (-> Eio.path (result unit Eio.Path.fs-error))) (val modified? : (-> Eio.path (option Instant.t))) (val open-in : (-> Eio.sw Eio.path (result Eio.source Eio.Path.fs-error))) (val is-file : (-> Eio.path (result bool string))) (val is-directory : (-> Eio.path (result bool string))) (type kind (| File Directory Symlink Special)) (val kind? : (-> Eio.path (option Eio.Path.kind))) (val link-kind? : (-> Eio.path (option Eio.Path.kind))) (val size? : (-> Eio.path (option int))) (val mkdirs : (-> Eio.path (result unit string))) (val read-dir : (-> Eio.path (result (list string) string))) (val rmtree : (-> Eio.path (result unit string))))","examples":[]},{"name":"Tz","kind":"module","type":"(sig (val load? : (-> Eio.path string (option (Tz.t Tz.zoned)))))","examples":[]},{"name":"mgr","kind":"type","type":"(type mgr)","examples":[]},{"name":"Process","kind":"module","type":"(sig (val run : (-> Eio.mgr (list string) (result unit string))) (val read : (-> Eio.mgr (list string) (result string string))) (type failure (| (Missing string) (Failed int string string) (Signaled int string string) (Not-run string))) (val capture : (-> Eio.mgr (list string) (result string Eio.Process.failure))))","examples":[]},{"name":"sem","kind":"type","type":"(type sem)","examples":[]},{"name":"Semaphore","kind":"module","type":"(sig (val make : (-> {n : int | (> n 0)} Eio.sem)) (val with-acquire : (-> Eio.sem (-> unit a) a)))","examples":[]},{"name":"Stream","kind":"module","type":"(sig (val add : (-> (Stream.t a) (sendable a) unit)) (val take : (-> (Stream.t a) a)))","examples":[]},{"name":"Flight","kind":"module","type":"(sig (type (t k v e)) (val make : (-> (~cap : {n : int | (> n 0)}) (?policy : Bounded.policy) (?weight : (sendable (-> v int))) (?max_weight : {w : int | (> w 0)}) (?ttl_ms : {n : int | (> n 0)}) unit (Eio.Flight.t (sendable k) (sendable v) (sendable e)))) (val get : (-> (Eio.Flight.t k v e) (~now : Bounded.stamp) k (-> unit (result v e)) (result v e))) (val find? : (-> (Eio.Flight.t k v e) (~now : Bounded.stamp) k (option v))) (val remove : (-> (Eio.Flight.t k v e) k unit)) (val length : (-> (Eio.Flight.t k v e) int)) (val in-flight : (-> (Eio.Flight.t k v e) int)) (val sweep : (-> (Eio.Flight.t k v e) (~now : Bounded.stamp) unit)))","examples":[]},{"name":"Disk","kind":"module","type":"(sig (type t) (val make : (-> (~dir : Eio.path) (~max_bytes : {n : int | (> n 0)}) (?max_files : {n : int | (> n 0)}) (?policy : Bounded.policy) unit (result Eio.Disk.t string))) (val get? : (-> Eio.Disk.t string (option string))) (val put : (-> Eio.Disk.t string string (result Bounded.added string))) (val remove : (-> Eio.Disk.t string (result unit string))) (val length : (-> Eio.Disk.t int)) (val bytes : (-> Eio.Disk.t int)))","examples":[]}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl sig --format json Nope
  nl: Nope is neither a file nor a prelude module
  [2]

nl emit --format json: the formatted OCaml and the map from nl definitions to OCaml lines.

  $ nl emit --format json --deterministic shape.nl
  {"module":"Shape","ocaml":"type shape = Circle of float | Rect of float * float | Empty\n\nlet area (s : shape) : float =\n  match s with\n  | Circle r -> 3.14159 *. (r *. r)\n  | Rect (w, h) -> w *. h\n  | Empty -> 0.0\n","map":[{"nl":{"file":"shape.nl","start":0,"end":56,"line":1,"col":1,"end_line":1,"end_col":57,"path":[0]},"ml":{"line":1,"col":1}},{"nl":{"file":"shape.nl","start":59,"end":183,"line":4,"col":1,"end_line":8,"end_col":18,"path":[1]},"ml":{"line":3,"col":1}}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl emit --format json --deterministic broken.nl
  {"schema":1,"code":"type/unbound","severity":"error","message":"unbound name g","explanation":"Every name must be bound by a definition, a pattern, a parameter or the prelude before it is used; this one is bound nowhere in scope.","span":{"file":"broken.nl","start":25,"end":26,"line":1,"col":26,"end_line":1,"end_col":27,"path":[0,5,0]},"env":[{"name":"n","type":"int"}],"fixes":[{"title":"define g or open the module that provides it","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/unbound","see":[]},"root_cause_id":"034f64"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

nl emit --out DIR writes a dune project; bin/main.ml only when the file defines main.

  $ nl emit --format json --deterministic --out proj main.nl | tail -1
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ find proj -type f | sort
  proj/.ocamlformat
  proj/bin/dune
  proj/bin/main.ml
  proj/dune
  proj/dune-project
  proj/main_lib.opam
  proj/src/dune
  proj/src/main.ml
  $ cat proj/bin/main.ml proj/src/dune proj/bin/dune proj/dune-project
  let () = Eio_main.run Main_lib.Main.main
  (library
   (name main_lib)
   (libraries eio_main nl_rt nl_rt.eio))
  (executable
   (name main)
   (libraries eio_main main_lib nl_rt))
  (lang dune 3.0)
  
  (name main_lib)
  $ nl emit --format text --out lib shape.nl
  $ find lib -type f | sort
  lib/.ocamlformat
  lib/dune
  lib/dune-project
  lib/shape.opam
  lib/src/dune
  lib/src/shape.ml
  $ cat lib/src/dune
  (library
   (name shape)
   (libraries nl_rt))
  $ nl emit --build shape.nl
  nl: --build needs --out DIR
  [2]
  $ nl emit --out bad --name Bad-Name shape.nl
  nl: --name Bad-Name: a library name is lowercase letters, digits and _, starting with a letter
  [2]
  $ nl emit --out bad --name main main.nl
  nl: --name main would clash with bin/main.ml
  [2]
