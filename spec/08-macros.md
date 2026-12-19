# 08. Macros and derivers

## 1. Overview
nl has three extension mechanisms. Tier 1 is declarative pattern macros (v0). Tier 2 is built-in derivers (v0). Tier 3 is procedural macros and user-defined derivers (not in v0, 09 §3.18). All macros MUST be hygienic, MUST run before type checking, and MUST be inspectable with `nl expand`. A macro is ordinary nl syntax in and ordinary nl syntax out; there is no second language, as there is with ppx.

Precedents: Racket's sets-of-scopes (Flatt 2016), `syntax-rules`, Rust `macro_rules!` fragments, `ppx_deriving`, `ppx_yojson_conv`, `ppx_sexp_conv`.

## 2. Tier 1: pattern macros

### 2.1 Definition syntax

```
(defmacro name
  :usage "(name arg ...)"
  :literals (lit ...)
  (pattern template) ...)
```

- `:usage` is required (`expand/missing-usage` otherwise) and is exactly one call form of the macro, which one clause must accept (§5); it is the macro's example, so no prose may follow it (`expand/usage-shape`). `:literals` is optional. One or more `(pattern template)` clauses follow, written with `()`. There is no `:doc`: an option `:doc` is `expand/bad-shape` "unknown option :doc (:usage is the macro's example)" (§10).

- Clauses are tried top to bottom; the first match wins.
- The head position of a pattern is `_` and is ignored.
- If no clause matches, expansion fails at the use site with `expand/bad-shape` (§2.2).
- Clause order, the literals list and `_` follow `syntax-rules`. Fragments follow Rust `macro_rules!`.
- `defmacro` MUST appear at module top level (`expand/defmacro-position` otherwise). There is no local macro form (`let-syntax`) in v0.

### 2.2 Patterns

- An identifier in a pattern is a pattern variable, except `_` and identifiers listed in `:literals`.
- A literal matches only an identifier with the same name and the same binding at the use site and the definition site (the `syntax-rules` rule).
- **Brackets are significant.** `(...)`, `[...]` and `{...}` in a pattern match only a list with the same bracket kind (02 §2). In a template the bracket kind written is the bracket kind produced. A substituted fragment keeps its own brackets.
- **Fragments.** A variable MAY be annotated `x:frag`, written as one token with no spaces. A spaced `:` remains a type annotation (02 §1). The v0 fragments are:

| Fragment | Matches |
|---|---|
| `:ident` | a single identifier |
| `:expr` | a form in expression position (shape only, no types) |
| `:type` | a type expression |
| `:pat` | a pattern |
| `:block` | a `(do ...)` form |
| (none) | any one tree |

- A fragment test is structural and shallow. It checks the syntactic category of the head and the bracket kind, not well-formedness or typing, and it does not expand first. Further checking happens after expansion.
- A mismatch is reported at the use site with the clause, the variable and the expected fragment, for example "argument 2 of `let-result`: expected :ident, found `(f x)`". Full `syntax-parse` classes are out of scope for v0.
- **Repetition.** `p ...` matches zero or more `p`; repetitions nest (`((a b ...) ...)`). A variable MUST appear in the template under at least as many ellipses as in its pattern; fewer is `expand/ellipsis-depth` at definition time. A variable with fewer ellipses than the template position is replicated.
- **Flattening.** `t ... ...` flattens two levels.
- **Escape.** `(... ...)` produces a literal `...`.
- At most one ellipsis per list level in a pattern. Tail patterns after it are allowed: `(a ... z)`.

### 2.3 Hygiene

**Scheme.** v0 uses mark-and-rename with definition-site resolution (Dybvig style), not full sets-of-scopes.

1. Each expansion step gets a fresh mark `#n`.
2. Every binder that comes from the template (a `fn` or `lambda` parameter, a `let`/`let?`/`letrec` name, a `match` pattern variable, a `type` or `fn` name introduced by the template) is renamed `name#n`. Binders that arrive through pattern variables are never renamed.
3. Every free identifier that comes from the template resolves in the environment of the `defmacro`, not the use site. It is bound to a binding identity at definition time, so a local shadowing at the use site cannot capture it.
4. Identifiers that come from pattern variables keep their use-site resolution.
5. A free template identifier that is unbound at the definition site is `expand/unbound-template-id` at definition time.

Consequence: a template cannot capture a user name on purpose. Anaphoric macros (`aif` with an implicit `it`) do not work; the name must be passed as an argument (example 6).

**Justification.** Sets-of-scopes solves hygiene for procedural macros, macro-generating macros and nested binding forms, which are exactly the v0 non-goals (§8). For declarative, non-generating macros, rename-plus-definition-site resolution is sound, and every program it accepts means the same under sets-of-scopes. It is much simpler to implement and to render in `nl expand`. The front-end SHOULD keep marks as syntax-object properties so that a scope-set implementation would not change observable behaviour. Hygiene covers the value and type namespaces, constructors, and field names. Record field labels written literally in a template resolve to the definition site's type.

**Module hygiene.** A macro exported from module `M` MAY reference names of `M` that its nl `sig` does not export. They resolve by binding identity and need not be visible at the use site in nl. A reference from outside `M` is emitted `M.x`, and the emitter adds every such hidden name to `M`'s generated signature (its inline `sig … end`, or the `.mli` for a file signature) with a `(* macro-internal *)` comment so the expanded OCaml compiles (11 Addenda); they remain invisible to nl code. A template's free value name that `M` does not bind resolves from `M`'s definition site outward (enclosing modules, for names defined before `M`; then the prelude), never at the use site; if none binds it, it is `type/unbound` at the use site.

**Known gaps.** (a) A macro defined in an enclosing module and used in a nested module resolves its free names by name from the use site, so a binding of the nested module that shadows a template name captures it. (b) Macros defined inside functor bodies resolve free names at the use site; functor and named-sig signatures get no `(* macro-internal *)` lines.

**Marks are not source.** `#n` is not in the identifier alphabet of 02 §1. It appears only in `nl expand` output (§4.2) and diagnostics, never in files the reader accepts.

### 2.4 Termination and scope

- Expansion depth is limited to 128 nested expansions per form and total work to 100,000 steps. Both limits are fixed for checking and building; only `nl expand --depth N` (§4.2) sets a different nesting limit, for that expansion.
- Exceeding either limit is `expand/limit`, which prints the macro-use chain (deepest 10 frames plus the first 3). It is never silently accepted (10 §5).
- Macros are module-scoped and visible in their own module after the definition.
- A macro is exported only if its module's `sig` lists it as `(macro name)`. An export carries its `:usage`. Importing modules do not see unexported macros (`expand/unknown-macro`). There is no implicit export, so an agent sees the whole surface by reading the signature.

## 3. Tier 2: derivers

### 3.1 Syntax

```
(type point (record (x : int) (y : int))
  (derive show eq compare hash yojson sexp gen))
```

`derive` is the trailing clause of a `type` definition (02 §3.1) and, in a `sig`, of a type spec: `(type t (derive show))`. Derivers are compiler built-ins. They read the type definition and produce definitions, using the same hygiene machinery as Tier 1, so generated binders never collide with user names. Listing an unknown deriver is `expand/derive-unknown`.

A constructor of a variant may end with `(key "wire")`, the tag it has on the wire (§3.3). A once type (03 §4.8) derives nothing: every deriver on it is `expand/derive-once`, because a derived function uses its argument freely.

A prelude `.nli` `type` item may carry `(target ocaml)` or `(target melange)` as its last attribute, after `(audit …)` (11 §6): it is a property of the item, not of a deriver, so the derive clause and every deriver in this section are unaffected by it, and a type with a `(target melange)` item among its field types is refused wherever it is used (`emit/target-unsupported`, 03 §4.11). A deriver is itself gated by target (03 §4.11): under `--target melange` the derivers `yojson`, `sexp`, `gen` and `sql-params`, `sql-row` and `sql-conflict` are refused with `emit/target-unsupported`, because their output uses `Yojson`, `Sexplib0`, `Gen` or `Sql`, which have no Melange runtime; `show`, `eq`, `compare`, `hash` (a hash value is per target, 03 §4.11), `of-req-json`, `to-req-json` and `route-params` are allowed (`show` prints through `Nl_rt.Pp`, `to-req-json` writes through `Nl_rt.Json_write` and `route-params` builds `Nl_rt.Route_core` values, all tabled for melange). Under `--target ocaml` no deriver is refused.

### 3.2 The v0 set

`T` is the type name. nl names are on the left; the emitted OCaml name is the nl name under the rules of 11 §5 (`show-point` becomes `show_point`). Names follow `ppx_deriving`, `ppx_sexp_conv` and `ppx_yojson_conv`, with one uniform rule: there is no special case for a type named `t`.

| Deriver | Generates (nl) | Notes |
|---|---|---|
| `show` | `pp-T`, `show-T` | `ppx_deriving.show` |
| `eq` | `equal-T` | `ppx_deriving.eq`; the exported way to compare an abstract `T` (`=` stays rejected on abstract types, 03 §5) |
| `compare` | `compare-T` | `ppx_deriving.ord`; the exported way to order an abstract `T` (`<` etc. stay rejected) |
| `hash` | `hash-T`, `hash-fold-T` | combinators in `Nl_rt.Hash` (prelude `Hash`), no ppx_hash; a hash value is per target (63-bit natively, 32-bit under melange): never persist it or compare it across targets |
| `yojson` | `T-to-yojson : (-> T Yojson.Safe.t)`, `T-of-yojson : (-> Yojson.Safe.t (result T (| (Json_error string))))` | `ppx_deriving_yojson` encoding |
| `sexp` | `T-to-sexp : (-> T Sexp.t)`, `T-of-sexp : (-> Sexp.t (result T (| (Sexp_error string))))` | `ppx_sexp_conv` encoding |
| `gen` | `gen-T : (Gen.t T)` | QCheck generator with default sizes (05 §2); a recursive type is generated under `Gen.sized` (§11, item 9) |
| `of-req-json` | `T-of-req-json : (-> Req.json (result T (| (Json_error string))))` | decoder only, the `yojson` shapes over `Req.view-json`/`Req.member?` with string leaves as `Req.text` (below) |
| `to-req-json` | `T-to-req-json : (-> T Req.json-out)` | encoder only, the inverse of `of-req-json`: a JSON fragment whose text is still request text (below) |
| `route-params` | on a record: `T-route-params : (Route.params T)`; on a variant of nullary constructors: `T-route-param : (Route.param T)` | a route's params codec: path and query values, and body-only JSON fields (below) |
| `sql-params` | `T-to-sql : (-> T (list (tuple string Sql.value)))` (= `(Sql.params T)`) | a record of encoded fields, wire name the field name or its `(key "…")`; an encoder of query parameters only, with no decoder (03 §4.10) |
| `sql-row` | `T-of-sql : (-> Sql.row (result T Sql.decode-error))` (= `(Sql.rows T)`) | a record read by column name |
| `sql-conflict` | `T-of-sql : (-> string (option T))` (= `(Sql.conflicts T)`) | a variant of nullary constructors, keyed by constraint name |

A deriver set MAY be limited per type. There are no implicit dependencies: `compare` does not give `eq`.

**Generate directly in the front-end** and emit plain OCaml functions; do not emit `[@@deriving]` attributes for ppx. Reasons: the result is inspectable in `nl expand --derive`; there is no ppx pipeline, no dependency on ppx_deriving versions and no dune stanza to keep in sync; output is stable and can be snapshot-tested. Runtime support is the small `Nl_rt` library plus `yojson` and `sexplib0` (11 §5).

### 3.3 Shapes and wire formats

- Records derive field by field in declaration order; variants per constructor; tuples and aliases structurally.
- yojson, records: `{"x": 1, "y": 2}`. yojson, variants: `["Circle", 3.0]`; nullary constructors `["Red"]` (the `ppx_deriving_yojson` default).
- sexp: `(Circle 3.)` (OCaml float text) and `((x 1) (y 2))` (the `ppx_sexp_conv` default).
- show: `pp-T` prints with the `Format` prelude printers (`Nl_rt.Pp`), in OCaml literal syntax as `ppx_deriving.show` does. Records `{ x = 1; y = -2 }` (fields in declaration order; an `(opaque)` field prints `<opaque>`); nullary constructors `Empty`; one argument `(Circle 3.)`, parenthesised when its text starts with `-`: `(Some (-1))`; several arguments as a tuple `(Rect (1., 2.))`, `(Node (Leaf, 1, Leaf))`; tuples `(1, true)`; lists `[1; 2]`, arrays `[|1; 2|]`; `int` `-2`, `float` `0.5` / `3.` (OCaml `%F`), `string` `"a\"b"` (OCaml `%S`), `char` `'c'`, `bool` `true`, `unit` `()`; `option` and `result` as constructors (`None`, `(Ok 1)`); an error row `(| ..)` prints `<opaque>`. `show-T` is `(Format.to-string pp-T)`. An alias prints as its body type.
- Decoders and their messages. `T-of-yojson` and `T-of-sexp` return `(result T (| (Json_error string)))` and `(result T (| (Sexp_error string)))`; they chain with `let?` over that row, report the first failure, and never raise. Extra object fields are ignored (yojson); a missing field is the field's `(default e)` if it has one, else an error. Messages: record or variant level errors are prefixed with the type name, `T: expected object` (sexp: `T: expected list`), `T: missing field x` (the wire key), `T: unknown constructor C`, `T: wrong number of arguments for C`, `T: expected constructor`; errors inside a builtin are unprefixed, `expected int`, `expected float`, `expected string`, `expected bool`, `expected unit`, `expected char`, `expected list`, `expected tuple`, `expected option`, `expected result`. The unknown-constructor message uses the tag text when the tag is a string (yojson) or an atom (sexp).
- Wire encodings in full: yojson `float` decodes from an `Int` too; `char` is a string of length 1; `unit` is `null`; `option` is `null` / the value; `result` is `["Ok", x]` / `["Error", e]`; tuples, lists and arrays are JSON arrays. sexp: `int`, `float` (`Float.to_string`, so `3.`), `string` and `char` are atoms, `bool` is `true`/`false`, `unit` is `()`, `option` is `()` / `(x)`, `result` is `(Ok x)` / `(Error e)`, tuples, lists and arrays are lists. A type parameter `a` is encoded by the extra argument `a-to-yojson` / `a-of-sexp` (and so on), taken before the value. An error row `(| ..)` in a field or argument is `expand/derive-unsupported` for both. An `(opaque)` field without `(default e)` under `yojson` or `sexp` is `expand/derive-attr` (`opaque field x needs (default e)`); the `(default e)` expression is macro-expanded before it is spliced into the decoder.
- `of-req-json` decodes a request body, `Req.json` (03 §4.7), with the shapes, field attributes, defaults and messages of `T-of-yojson`, through `Req.view-json` and `Req.member?` (both destructors, 04 §2). Its leaves: `Req.text` from a JSON string (`expected string` otherwise; an integer too large for an `int` decodes as `Req.String` (parity with `Json.view`), so a `Req.text` field accepts a bare huge number); `Req.json` itself, the identity leaf (the subtree passes through unchanged, so `(j : Req.json)`, `(option Req.json)` and `(list Req.json)` need no hook); `int`, `float` (also from an `Int`), `bool` and `unit` as for `yojson`. A `string` or `char` anywhere in a field type is `expand/derive-unsupported` (for a field: "under `of-req-json` a string field is request text: type it `Req.text` or mark it `(opaque)`", the same with `char`; for a constructor argument or an alias, the same reason without the `(opaque)` advice); an `(opaque)` field with its `(default e)` is skipped. When a JSON object repeats a key, the first occurrence wins (`Req.member?` returns it and the later ones are ignored). `Req.json?` parses with `Yojson.Safe` and refuses its extensions: `NaN`, `Infinity`, `-Infinity`, a tuple `(1, 2)` and a variant `<"A">` give `None`, as the browser's `JSON.parse` does, so no request can carry a float that `to-req-json` would abort on; `/* */` and `//` comments are refused on both targets (03 §4.7: natively any `/` outside a string literal is refused before parsing, and `JSON.parse` refuses them under melange). A number that overflows to an infinity (`1e400`) gives `None` on both targets (under melange the tree `JSON.parse` returns is walked for a non-finite number). Variant and `result` tags are request text, so they are matched through the gate `Req.one-of?` against the type's own constructor names, and an unknown tag is `T: unknown constructor` without the tag (no request text in the message, so the derived code counts nothing in `trust.provenance`). A type parameter `a` takes an `a-of-req-json` argument; a nested type `M.u` resolves to `M.u-of-req-json`. There is no encoder: a request body is not re-emitted.
- `to-req-json` is the encoder `of-req-json` lacks, both-target, and writes exactly what `of-req-json` reads: a record is a JSON object in field order with each field under its `(key "…")` or name (a dotted key such as `"session.user"` is one flat key, as `Req.member?` reads it), an `(opaque)` field is not written (no `(default e)` is needed unless a decoder is derived too); a variant is `["C", a1, …]` with the constructor's key or name as tag, a nullary constructor `["C"]`, and a keyed or `Unknown`-bearing variant (below) writes a nullary constructor as the bare string and the `Unknown` arm as its carried text; `option` is `null` / the value, `result` `["Ok", x]` / `["Error", e]`, tuples, lists and arrays JSON arrays, `unit` `null`, `int` and `bool` JSON literals, `float` the shortest `%.15g`/`%.16g`/`%.17g` text that reads back as the same float with `.0` on an integral value (NaN or an infinity aborts, `nl: to-req-json: NaN or infinity in a float`, as division by zero does, 03 §6.2: in a `Web` handler, `Route.dispatch` included, that ends the request with a 500 and closes its connection; elsewhere it ends the process; so a float that may be non-finite belongs in `(option float)` or a `Decimal`; writing `null` would read back as `None` in an `(option float)` and a string would have to be accepted from requests); a `Req.text` leaf is a JSON string, escaped per RFC 8259 (quote, backslash, the short escapes, `\u00XX` for any other byte below 0x20, every other byte as is: request text is not UTF-8 validated, and an invalid sequence reaches a browser as U+FFFD replacement characters, because `Response.text()` and the JavaScript boundary decode lossily, not as a parse failure; `<`, `/`, U+2028 and U+2029 are written raw, which is right for an HTTP body read by `JSON.parse`, so the text must never be inlined in an HTML `<script>`); a `Req.json` field is written back with `Req.json-of-tree`, strict JSON through the same writer. Any other type `T` resolves by the naming rule to the hook `T-to-req-json` (the suffix kind `to-req-json`, like `to-yojson`): the prelude provides `Date.t-to-req-json` (`"YYYY-MM-DD"`), `Date.weekday-to-req-json` (`"Mon"`..`"Sun"`), `Instant.t-to-req-json` (RFC 3339), `Duration.t-to-req-json` (`"PT90S"`) and `Decimal.<a>-to-req-json` (the scaled string), each the string its `-of-req-json` hook reads; a user type writes its own or derives one. The result type is `Req.json-out`, a JSON fragment: opaque to nl, a string at run time, minted only by the writers, so `Req.json-array : (-> (list json-out) json-out)` and `Req.json-object : (-> (list (tuple string json-out)) json-out)` splice only written fragments and a hand-written caller cannot forge structure (`(Req.json-array [(Req.json-int 1) t])` with `t : Req.text` is `type/mismatch`). Its one exit is `Req.json-out-text : (-> json-out Req.text)`, not `string`: a written `Req.text` leaf is still request bytes, quoted and escaped but not validated, and 03 §4.7 has no JSON gate, so the document stays request text (a server sends it as a body; reaching a `string` sink takes a gate or `Req.unchecked`). A user hook `T-to-req-json` has the type `(-> T Req.json-out)` and is built from the writers. A `string` or `char` anywhere in a field type is refused exactly as under `of-req-json`, with the deriver's name in the message ("under `to-req-json` a string field is request text: type it `Req.text` or mark it `(opaque)`"), and the provenance rows below refuse `Secret.t`, `Html.t`, `Url.t` ("it has no to-req-json hook: keep the text as `Req.text` in the encoded type"), `Idem.key`, `Datetime.t`, `Tz.t` and `Eio.Mono.stamp`, as the Sql and Mssql handle rows (below) refuse every handle and config. A route writes its reply with this encoder (`Route.dispatch`) and a body-only params field with it too (`route-params`, below); a record field typed `Req.json-out` itself has no row and no hook, so it is an unbound name (09 §3.16). The derived code calls the prelude JSON writer `Req.json-text`, `json-string`, `json-int`, `json-float`, `json-bool`, `json-null`, `json-array`, `json-object` and `json-of-tree`. Two live fields of one record with the same wire key are `expand/derive-key-dup` under every serial deriver (a repeated key reads first-wins natively and last-wins under `JSON.parse`). Derived `result` codecs refer to the prelude `Ok`/`Error`; a constructor of that name in the file breaks them. The round trip holds on one target: for every value `x` of a type deriving both, natively `(T-of-req-json j)` is `(Ok x)` where `j` parses `(T-to-req-json x)`, except for the collisions of the `Unknown` arm below, `(option (option t))` (`(Some None)` writes `null`, which reads back as `None`) and a NaN or infinite float (an abort). Across targets (a native server and a melange client) it holds only within the browser's int, because the melange reader classifies a JSON number as an `int` only when it is integral and within -2^31..2^31-1: an `int` beyond that range, a `Decimal` whose scaled value exceeds melange's `max_int` (cents above 21 474 836.47) and `-0.0` (read back as `+0.0`) do not round-trip, and the failure is a decode error, not a changed value. The other way, the melange writer (`Req.json-of-tree` over a `JSON.parse` tree) writes an integral number outside ±2^31 as a float (`4294967296.0`), since melange's reader classified it as one. A type shared with a melange client holds the browser's int, as `route-params` already does; a native-to-native use of a 63-bit int is legitimate, so nothing refuses it at run time. The melange `float` writer writes what the native one writes.
- `route-params` derives on a record `P` without type parameters the params codec `P-route-params : (Route.params P)`, built with `Route.make-params` from three parts: the field list (`Route.field` or `Route.list-field` with the field's name, its wire name, `(key "…")` or the name, and its codec), an encoder writing each live field's wire name and texts in field order (`Route.put`, `Route.put-list`; the texts are not percent-encoded, that is the route's job at use), and a decoder reading them back through a lookup by wire name (values in request order, `[]` when absent) with `let?` over `Route.one` / `Route.many`, stopping at the first bad field; an `(opaque)` field is neither listed nor written and decodes to its required `(default e)`. A field type is `int` (`Route.int-param`: canonical decimal within the browser's -2^31..2^31-1, so `007`, `-0`, `+5` and `2147483648` are refused), `bool` (`Route.bool-param`: `true` / `false` exactly), `Req.text` (`Route.text-param`, the identity), `Date.t` (`Route.date-param`, `YYYY-MM-DD`), a type `T` with the hook `T-route-param` (the suffix kind `route-param`), or `(list t)` of one of those (a repeated query key, collected in order); `route-params` on a variant of nullary constructors generates that hook, `T-route-param : (Route.param T)` by `Route.enum-param`, the constructors by wire tag (key or name), matched exactly. A `string` or `char` anywhere in a field type is `expand/derive-unsupported` at the field: "`route-params` field F : T: request text: type it `Req.text` (int, bool, Req.text, Date.t, a nullary variant or a list of one)". Any other field type (another prelude type such as `Instant.t` or a `Decimal`, a member of the same `(and …)` group that is not a nullary variant, `float`, `unit`, `option`, a tuple, a list of lists, a refinement) is a body-only JSON field: `(Route.json-field "f" "wire")` in the field list, written as one JSON text by its `to-req-json` walk (`[(Req.json-out-text …)]`) and read back by `(Route.one-json DEC "wire" (get "wire"))` through its `of-req-json` walk, so the type needs the hooks those walks name; `Route.make` and the checker refuse such a field in the path and on `Get`/`Head`/`Delete` (`route/param-type`); a constructor with a payload (an `Unknown` arm included) is refused on the variant, a parameterised type and an alias or tuple are refused, two fields with one wire name are `expand/derive-key-dup`, and an `(opaque)` field without a default is `expand/derive-attr`. Before the field kinds, every live field's type goes through the shared provenance table: a Sql or Mssql handle or config, `Secret.t` (a secret is never a path, query or body value) or `Eio.Mono.stamp`, anywhere in it is `expand/derive-unsupported` with the row's reason, "`route-params` field F : T: a query is a handle: build it where it is used, from its literal text" (fix: mark the field `(opaque)`), as under every other deriver. The rows of `Html.t`, `Url.t`, `Idem.key`, `Datetime.t` and `Tz.t` do not name `route-params`, so such a field becomes a body-only JSON field and the build stops at the missing `to-req-json` hook, an unbound name, with nothing leaked (09 §3.16). A refined `int` is a body-only field too, so it is refused on a `Get` route although `lint/unrefined-int` asks for one. Decode messages name the wire name only, never the request text: `id: missing`, `id: repeated` (a scalar given twice), `id: expected int` (`bool`, `text`, `date YYYY-MM-DD`, or the variant's name). A sig item `(type q (derive route-params))` declares the record codec `q-route-params` (so on a type that is a variant in the implementation it declares a value the implementation never defines, a missing-value mismatch); a variant's `T-route-param` is declared by hand. A user type named in a field that is not in the group is taken as a path or query value (its hook `T-route-param`), never as a body field, because a deriver reads only its own declaration group: a body-only record or payload variant belongs in the params record's `(and …)` group or behind a prelude type, and a type outside the group without `T-route-param` is an unbound name at type checking (no deriver hint names the missing hook). `Date.weekday` has no `route-param` hook, so a weekday field is a body-only JSON field, refused in the path and on `Get`. `Route.params`, `Route.param` and `Route.field` are opaque runtime records, inlined in module mode, so they may not appear in an emitted module's signature; `Route.encode-params` and `Route.decode-params` apply a params codec.
- Field attributes are limited to `(key "name")`, `(default expr)` and `(opaque)`, written after the field type: `(x : int (default 0))`. `opaque` makes the field skipped by `eq`, `compare`, `hash` and serialisation and printed as `<opaque>` by `show`; `T-of-yojson` then supplies the field's `default`. An unrecognised attribute is `expand/derive-attr`.
- **Constructor keys**. `(key "wire")` is the last element of a constructor form: `(| (New (key "new")) (In-progress (key "in_progress")) (Unknown string))`. It sets the tag for `yojson`, `sexp`, `of-req-json`, `to-req-json` and `route-params`; an unkeyed constructor keeps its name. Keys, together with the names of the unkeyed constructors, must be distinct on the wire (`expand/derive-key-dup`, once per variant). The attribute is accepted only on a variant that derives at least one of those five, or `sql-conflict` (where the key is a constraint name, the SQL derivers below); on a variant without such a deriver, in a `sig` type item, in a `.nli` type item (keys go on the definition), on the `Unknown` arm, and when empty it is `parse/bad-form`.
- **The `(Unknown string)` arm.** A constructor named `Unknown` with exactly one payload, `string` (`Req.text` under `of-req-json`), is recognised by name and payload shape, not by an attribute. It decodes any string that is not another constructor's tag, and its encoder emits the carried string. This is the shape of a status type that another system may extend. A variant with an unrelated `Unknown string` constructor gets the same catch-all decoding.
- **Wire shape of a keyed or `Unknown`-bearing variant.** Such a variant encodes a nullary constructor as a bare string (`"new"`, sexp atom `new`), not as `["New"]`, and a constructor with arguments in the list form with its key as tag. Decoders accept the bare form and the list form with the key as tag (`["new"]`); list-form payload arguments of an `Unknown` arm are dropped. Two collisions follow and are inherent: `(Unknown "new")` encodes to `"new"` and decodes as `New`, and the list form `["Unknown","x"]` decodes to `Unknown "Unknown"`. The derived round-trip property (`gen` and `eq`) over a variant with an `Unknown` arm is therefore not stated (09 §3.14). Variants with neither keys nor an `Unknown` arm keep the `ppx_deriving_yojson` shape above.

Provenance types are refused per deriver, so no deriver launders request text or a secret into a `string`. The table below lists, per type, the derivers it allows and refuses; a refused deriver on a field (or constructor argument or alias) that mentions the type anywhere is `expand/derive-unsupported` with the row's message, and `(opaque)` on the field skips it as for any field. The allowed derivers resolve by name to the prelude hooks (`Req.equal-text`, `Html.pp-t`, ...).

| type | derives | refused (`expand/derive-unsupported`) |
|---|---|---|
| `Req.text` | `eq`, `compare`, `hash`; under `of-req-json` and `to-req-json` it is the string leaf | `show`, `yojson`, `sexp`, `gen`: "`Req.text` holds request text; print it with `Req.unchecked` or mark the field `(opaque)`" |
| `Secret.t` | none | every deriver, `of-req-json`, `to-req-json` and `route-params` included: "`Secret.t` is never printed, serialised, compared structurally or generated; mark the field `(opaque)`" |
| `Req.json` | `of-req-json` and `to-req-json` only, as the identity leaf | `show`, `eq`, `compare`, `hash`, `yojson`, `sexp`, `gen`: "`Req.json` is a request body; decode it with `(derive of-req-json)` or mark the field `(opaque)`" |
| `Html.t`, `Url.t` | `show`, `eq`, `compare`, `hash` | `yojson`, `sexp`, `gen`: "decode into `string` and build with `Html.text`/`Url.of-string?`"; `of-req-json`: "decode into `Req.text` and build with `Html.of-req`/`Url.of-req?`"; `to-req-json`: "it has no to-req-json hook: keep the text as `Req.text` in the encoded type" |
| `Idem.key` | `show` | `eq`, `compare`, `hash`, `gen`, `yojson`, `sexp`, `of-req-json`, `to-req-json`: "`Idem.key` is printed only; compare keys with `Idem.to-text` or mark the field `(opaque)`" |

Decimal hooks. A field of a qualified `Decimal` alias (`Decimal.cents`, `pnl`, `ticks`, `micros`, `bp`) resolves, by the naming rule above, to hooks the `Decimal` module provides for each alias `a`: `Decimal.pp-a`, `Decimal.equal-a`, `Decimal.compare-a`, `Decimal.hash-fold-a`, `Decimal.a-to-yojson`, `Decimal.a-of-yojson`, `Decimal.a-to-sexp`, `Decimal.a-of-sexp`, `Decimal.a-of-req-json`, `Decimal.a-to-req-json` (the scaled string) and `Decimal.gen-a`. Every hook that yields a value is typed with the alias, so derived code passes the refinement check; the decoders return `(result a (| (Json_error string)))` and `(result a (| (Sexp_error string)))`, the row the derived decoders chain with `let?`. `show` prints the scaled string (`0.500000`), `gen-a` draws uniformly within the alias bounds, and `eq`, `compare` and `hash` are integer comparison. The encoding in both formats is a string (`"12.5000"`), never a float. The JSON decoding rule: a string goes through the strict parser; an integer literal is whole units (`12` is `12.00` cents); a float is read through its shortest round-trip text, the first of `%.15g`, `%.16g`, `%.17g` whose `float_of_string` equals it, with exponent forms expanded exactly (`1e-05` is `0.00001`) and `nan` and `inf` refused. A failed parse (a surplus fraction digit, a sign the scale does not take, a value outside the alias bounds, a non-number) is the ordinary error row, `expected a decimal with at most N fraction digits`, unprefixed like the other builtin leaves. The sexp decoder takes an atom through the same strict parser. `Decimal.a-of-req-json : (-> Req.json (result a (| (Json_error string))))` is a gate (03 §4.7): a body string goes through the same strict parser and an integer is whole units, but a JSON float is refused (a request body states its money as a string), with the same error message. Derived code checks against the refinement checker for *bare* fields of a `Decimal` alias; a field of `(option Decimal.ticks)` or `(list Decimal.cents)`, or one with a `(default e)`, does not (the container hooks and the default arm defeat the refinement; this holds for any refined alias with hooks). `(derive gen)` over a record with a refined field is likewise refused by the checker (the `Gen.map` lambda binder's written refinement is not assumed, even for a single field); derive the other six and call `Decimal.gen-a` directly.

| type | eq, compare, hash | show | yojson, sexp | gen |
|---|---|---|---|---|
| `Decimal.cents`, `pnl` (scale 2), `ticks`, `bp` (scale 4), `micros` (scale 6) | integer comparison | scaled string | string; JSON decodes string, integer literal or float | `Decimal.gen-a`, uniform in the bounds |

Time hooks. A field of `Instant.t`, `Duration.t` or `Date.t` resolves by the same naming rule to the hooks of its own module, written with the module path: `Instant.pp-t`, `Instant.equal-t`, `Instant.compare-t`, `Instant.hash-fold-t`, `Instant.t-to-yojson`, `Instant.t-of-yojson`, `Instant.t-of-req-json`, `Instant.t-to-req-json`, `Instant.t-to-sexp`, `Instant.t-of-sexp` and `Instant.gen-t` (and likewise `Duration.` and `Date.`). The encoding in every serialising format is a string, never a number (a number is refused, since seconds or milliseconds is unknowable), and the decoders return the usual `(result T (| (Json_error string)))` and `(result T (| (Sexp_error string)))` rows, unprefixed like the other builtin leaves, with these messages: `expected an RFC 3339 timestamp with an offset, e.g. "2026-12-01T03:00:00Z"`, `expected a duration like "PT90S"` and `expected a date YYYY-MM-DD`. The grammars, the printers' digit rule and the range checks are 03 §4.9; the sexp and JSON text are the same strings. `gen` draws an instant uniformly over `[1970, 2100)`, a duration over ±30 days and a date over 1900-01-01 to 2100-12-31. A field of `Date.weekday` resolves the same way to the eleven hooks `Date.pp-weekday`, `Date.equal-weekday`, `Date.compare-weekday`, `Date.hash-fold-weekday`, `Date.weekday-to-yojson`, `Date.weekday-of-yojson`, `Date.weekday-of-req-json`, `Date.weekday-to-req-json`, `Date.weekday-to-sexp`, `Date.weekday-of-sexp` and `Date.gen-weekday`: `show` and the wire form are the bare string `"Mon"` to `"Sun"` (a JSON string, a sexp atom), the decoders take exactly those seven strings (`"mon"` and `"Monday"` are refused) with the message `expected a weekday Mon..Sun`, `compare` is ISO order (Monday first), and `gen` draws the seven uniformly.

`Datetime.t` and `Tz.t` take a phantom argument (`(Datetime.t z)`, `(Tz.t z)`; 03 §4.9) that their hooks do not, so the type walk drops the phantom argument of both: a field `(Datetime.t Tz.utc)` or `(Datetime.t z)` under `show`, `eq`, `compare` or `hash` resolves to `Datetime.pp-t`, `Datetime.equal-t`, `Datetime.compare-t` and `Datetime.hash-fold-t`, which order by instant, then zone name, and `show` prints the RFC 9557 text `2026-11-30T19:00:00-08:00[America/Los_Angeles]`. `Tz.t` derives `show` (its name) only. A view, a rule table and a monotonic stamp are not data, so the serialising derivers refuse them as the provenance types are refused (`expand/derive-unsupported`, `(opaque)` skipping the field):

| type | derives | refused (`expand/derive-unsupported`) |
|---|---|---|
| `Instant.t`, `Duration.t`, `Date.t` | all nine, `of-req-json` and `to-req-json` included (`Date.t` also under `route-params`, by `Route.date-param`); `eq`, `compare`, `hash` are integer comparison | none |
| `Date.weekday` | all nine, `of-req-json` and `to-req-json` included; the wire form is `"Mon"` to `"Sun"`, exact case; `compare` is ISO order | none |
| `Datetime.t` | `show`, `eq`, `compare`, `hash` | `yojson`, `sexp`, `of-req-json`, `to-req-json`, `gen`: "a view is not data: store the instant and the zone name" |
| `Tz.t` | `show` | `eq`, `compare`, `hash`, `yojson`, `sexp`, `of-req-json`, `to-req-json`, `gen`: "store the zone name" |
| `Eio.Mono.stamp` | none | every deriver: "a monotonic stamp is process-local" |

A record with a `(Datetime.t z)` field under `(derive yojson)` is refused by the row before the phantom argument is reached. A user module named like a prelude module switches these special cases off for that name: a module `Tz` declared anywhere in a file, nested included (a root one is refused, 03 §10), makes `Tz.t` in that file the user's own type, so every prelude special case for that name is skipped (the phantom drop and the refusal rows above; a user module `Html`, `Idem`, `Secret`, `Req` or `Url` does the same for the provenance rows), and the user's type owns its derivers. The rule is per file, not per scope: a nested `(module Tz …)` turns the rows off for every `Tz.t` written anywhere in that file, not only inside the nested module (09 §3.8).

SQL derivers (03 §4.10). `sql-params` and `sql-row` derive on a record without type parameters, `sql-conflict` on a variant of nullary constructors, and the names `to-sql` and `of-sql` are deriver-produced suffixes like `to-yojson` (so a hook resolves by the naming rule above). Each field encodes or decodes under its written type: `int`, `bool`, `float` and `string` by the `Sql.of-*` and `to-*?` functions, `Req.text` by `Sql.of-req-text` (params only), `(option a)` by `Sql.of-option` and a NULL check, and any other type `A.b` by its hooks `A.b-to-sql : (-> A.b Sql.value)` and `A.b-of-sql : (-> Sql.value (result A.b string))`, found by the `Decimal.cents` rule: `Instant.t`, `Date.t` and `Date.weekday` (the `"Mon"` form), the five `Decimal` aliases (`12.34` is 1234) and `Req.text` (to only). A decoder reports the first bad field with `(Missing-column name)` (no such column), `(Null-column name)` (NULL in a field that is not an `option`) or `(Bad-column name text)`, where a hook's `Error s` becomes `Bad-column name s`; extra columns are ignored. `sql-conflict` maps a constraint name to the constructor whose `(key "…")`, or its lowercased, underscored name, equals it, and any other name gives `None`.

| type | `sql-params` | `sql-row` |
|---|---|---|
| `int`, `bool`, `float`, `string`, `(option a)` of an accepted `a` | yes | yes |
| `Instant.t`, `Date.t`, `Date.weekday`, `Decimal.cents`, `pnl`, `ticks`, `micros`, `bp` | yes (the hooks) | yes (the hooks) |
| `(option Decimal.*)` | refused: "nullable scaled money: encode it as (option int) cents yourself" | yes; the field is decoded after the others, so the derived decoder passes the refinement check, but a payload later read from the field does not keep its refinement (09 §3.13) |
| `Req.text` | yes (`Sql.of-req-text`) | refused: "a column is not request text: type it `string`" |
| `Secret.t`, `Datetime.t`, `Tz.t`, `Eio.Mono.stamp`, `Html.t`, `Url.t`, `Idem.key`, `Req.json`, `Duration.t`, `Outcome.t`, `Sql.*` types | refused (`expand/derive-unsupported`, with the reason) | refused |
| `list`, `array`, `option` of `option`, `unit`, `char`, a mutable field | refused ("cast an array in SQL or encode it as text"; "NULL cannot nest"; "a column is one value") | refused |
| `(opaque)` field | refused ("`sql-params` binds every field of the record") | needs `(default e)` |

Every deriver is refused on `Sql.query`, `Sql.conn`, `Sql.pool`, `Sql.value`, `Sql.row` and `Sql.config` (a config holds the password) through the provenance rows. A `sql-row` record decodes an `(option <hooked>)` field after the plain ones, so when two fields are bad the first error reported is not always the first declared (within one field the order holds). `-of-sql` hooks are not in the `default-on-parse-failure` decoder family (10 §4), so `lint/default-on-parse-failure` does not look at them. Per-file prelude-name shadowing (a user module named `Decimal`, `Instant`, `Date` or `Req`) turns these rows off for the name as it does for the others above.

### 3.4 Parametric, recursive and abstract types

- **Parametric types.** `(type (tree a) ...)` derives functions taking one argument function per type parameter, as `ppx_deriving` does: `(equal-tree equal-a x y)`, `(pp-tree pp-a fmt v)`.
- **Recursive and mutually recursive types** (`and`) are supported. The derivers named in any member's clause apply to every member of the group, so the generated functions can call each other.
- **Termination.** Derived functions are checked like user functions (04 §2) and pass structurally, through the iterator table for `list`, `array`, `option` and `result` fields; none is marked `(partial)`. Two rules of the derived code make this hold for every supported shape. A record decoder reads each field with a destructor of the field list (`Yojson.Safe.member?`, `Sexp.field?`), so the field's value is a sub-term of the decoded value. A container nested inside a container (`(list (list t))`, `(array (option t))`, `(result t t)` inside a list, …) gets an eta-expanded element function, `(lambda (f e) (Format.pp-list pp-t f e))` or `(lambda (p q) (List.equal equal-t p q))`, never a partially applied iterator, which the iterator rule does not cover.
- **Function-typed fields** are `expand/derive-function-field` unless marked `(opaque)`.
- **Abstract types in signatures.** `(type t (derive show))` in a `sig` declares `pp-t` and `show-t` in the interface. The implementing module MUST provide them, by `derive` or by hand; a missing one is `type/missing-item`. A deriver never sees through an abstract type.
- **GADTs and existential types are rejected** (`expand/derive-gadt`: "cannot derive `show` for GADT `expr`: use a hand-written function"), as are private or extensible variants. Derived code needs a uniform recursion shape; GADTs need locally abstract types and per-constructor refinement (03 §4.4 forbids GADT derivers in v0).

### 3.5 The `sql-queries` expander

`(sql-queries Import.policy (principal Who)? (query NAME ..)+)` (02 §3.1, 03 §4.10 "Built queries") is a core form expanded by a compiler built-in that is not a deriver: it is no clause of a `type`, it reads the policy and snapshot files named below, and it writes a module per query and a principal module, not functions of a type. It runs in the expansion pass, beside the derivers and before typing. It replaces the form with ordinary items: the `Who` module (origin the `(principal ..)` clause, no expansion step) and one module per query (origin `("sql-queries", path of the (query ..) form)`, one expansion step each, macro `sql-queries`). A query's row and count types carry `(derive sql-row)`, expanded in the same pass under the query's origin, so no nested `derive/` origin points into generated nodes. Generated binders follow the derivers' hygiene: the decoder's row parameter is named apart from its type and fields (`sql-row#N` in `nl expand`). A failure of the expander itself (an exception, a generated tree that the scope check or the printer refuses, an empty expansion) is `internal/ice` at the `(query ..)` form ("sql-queries query NAME: the builder failed: ..", "the expansion failed: ..", "the expansion is empty: ..", "an unexpected exception: .."; at the `(principal ..)` clause "the principal module failed: .."), and that query yields nothing.

## 4. Phase separation and tooling

### 4.1 Phase separation

- **Expansion order is outside-in.** The compiler reads top-level items in order. If the head of a form names a macro (by lexical resolution, so a local binding with the same name shadows it) it expands first, and the result is re-examined until the head is a core form. Arguments are expanded only after substitution, in their final position. This is what lets macros control evaluation.
- **What a macro sees:** syntax trees, bracket kinds, identifiers, literals and spans. Not types, bindings (beyond the literal-binding test), module contents, or other expansions.
- **The one exception: `sql-queries` reads files**. Its expander reads the `.nli` that a top-level `(import MOD (ocaml "F.nli"))` of the same file names (resolved by the type checker's own rule), the `(sql-policy ..)` item in it, and the JSON snapshot that item's `(schema ..)` clause names, all through the compiler's source reader, and nothing else. It fails closed: an import it cannot find, a `.nli` it cannot read, a missing item or a snapshot that does not load or validate is `sql/build-policy` at the POLICY atom, and no query of the form is built. `nl serve`'s input trace therefore holds the `.nl`, every imported `.nli` and the snapshot, so a change to any of them is a cache miss. A staff or minted TYPE's module is also looked up among the file's own tops: one defined only below the form is `sql/build-policy`. It reads no types and no other module contents.
- **Type-dependent expansion is prohibited.** The type checker runs on the fully expanded program and never calls back into the expander. Anything that needs types uses derivers or ordinary functions.
- Derivers run when the `type` form is processed, before the generated definitions are checked. They MAY reference earlier macros, not later ones.

### 4.2 `nl expand`

- `nl expand FILE` prints the fully expanded program as nl source. Hygiene renames are shown as `name#2` suffixes, because collisions between `tmp` and `tmp#1` are what a reviewer wants to see. Under `--format json` the output is the object in 10 §3.
- `--node PATH` (or `FILE:LINE`) restricts output to one form; `--depth N` limits nesting.
- `--raw` strips all marks. If stripping would make two distinct bindings collide, `--raw` aborts with `expand/hygiene-capture`, since the output would not be a faithful program.
- `--step` prints one expansion step for the chosen form.
- `--trace` lists each expansion with the use-site span, macro name, matched clause index and depth.
- `--derive` also prints deriver output; without it derived items appear as `(derived T show)` stubs.
- A `(sql-queries ..)` form is always printed fully expanded, its decoders included, with or without `--derive`: the expansion is the review surface. The JSON's `steps` hold one `sql-queries` step per `(query ..)`; the built `Row` and `Counts` types are not listed in `derived`. `--sql-texts DIR` writes each built literal's T-SQL text to `DIR/NAME.CASE.sql` instead of printing the program (10 §3).

### 4.3 Dual spans in diagnostics

Every syntax object carries an origin chain: its own span plus the macro use it passed through. A diagnostic in expanded code reports (fields as in 10 §1):

- `span` (primary): if the offending node came from a pattern variable, the user-written span inside the macro call; otherwise the whole macro use site. Spans from macro output carry `origin` (10 §1).
- `secondary`: the template node in the macro definition, labelled "in this expansion of `m` (defined at file:line)".
- For type errors, a further `secondary` entry on the use site labelled "expanded to: ..." with the expanded form shown with `#n` suffixes.

The same applies recursively for nested expansions; the chain is truncated like the depth error.

A diagnostic or lint at a node that a `(sql-queries ..)` form wrote (origin `sql-queries`) is reported at the `(query ..)` form that produced it, the copies its principal cases share once per query; the expander's own refusals (`sql/build-*`, 10 §4) are at the offending node of the form. The `sql/*` errors there other than `sql/policy-write-set` are one `internal/ice` per query, naming its principal cases (03 §4.10 "Built queries", "The second check and lints").

## 5. Vocabulary

- Every `defmacro` MUST have `:usage`, exactly one call form; omission is `expand/missing-usage`, prose after the form is `expand/usage-shape`. The usage is the macro's example: an agent reads a module's vocabulary, not its patterns, and copies the usage. There is no `:doc` (§2.1). Every deriver's example is `(derive NAME)` and its entry lists the names it generates.
- `nl vocab` prints one line per prelude macro and core form, `name<TAB>usage`, for example `when<TAB>(when test:expr body:expr rest:expr ...)` (a core form's usage is `(core form)`, except `sql-queries`, which prints its usage and lists its clause heads as its `examples` under `--json`); derivers and prelude bindings appear only in `nl vocab --json`, the machine form, as `{"macros":[{name,shape,examples}],"derivers":[{name,examples,generates}],"bindings":[{name,type,examples}]}` (10 §3). Output is stable and sorted. `nl vocab --core` prints the 02 §7 summary.
- The `:usage` string MUST parse as a form accepted by one clause; otherwise `expand/usage-mismatch`. The usage line therefore cannot drift from the macro.

## 6. Core forms versus prelude macros

**Core forms (not macros; cannot be bound or redefined).** Exactly the list in 02 §6:
`fn val type module functor sig open require import defmacro splice test test-io property example measure qualifier pred invariant lemma lambda let let? letrec if match do parallel set! deref assert assume unreachable todo unsafe_sendable tuple record gadt derive with as or and not mutable sendable sql-queries`. `when` is contextual (02 §6).

Binding or defining one of these names is `expand/core-form-shadowed`. (`when` is core only as the guard keyword inside a `match` clause, `(pattern (when c) body)`; it is also the prelude macro below; see §11.)

`test`, `example`, `property`, `assert` and `let?` are core forms, not macros, so that diagnostics point at the form the author wrote and the compiler can give them dedicated checking (05, 03 §6).

**Prelude macros (hygienic Tier 1, written in nl):** `when`, `unless`, `cond`, `->`, `->>`. They are ordinary bound names and MAY be shadowed with the warning `expand/prelude-shadowed` (02 §6). The prelude source is shipped and readable and serves as the reference examples. Prelude macros MUST NOT use any facility unavailable to user macros. `->` and `->>` are expression-position macros; they do not interact with the type arrow `(-> a b r)`, which only occurs in type position. `fail` is also a prelude macro: `(fail C a ...)` → `(Error (C a ...))`.

## 7. Worked examples

All use only 02/03 syntax. Output forms are what `nl expand` prints.

**1. `when`**

```
(defmacro when
  :usage "(when test:expr body:expr rest:expr ...)"
  ((_ test body rest ...) (if test (do body rest ...) ())))
```
`(when (> n 0) (print-pos n) (f n))` expands to `(if (> n 0) (do (print-pos n) (f n)) ())`. `body` is required once so that `(do)` is never produced.

**2. `->` pipeline with ellipsis** (first-argument threading; `->>` is last-argument)

```
(defmacro ->
  :usage "(-> x step rest ...)"
  ((_ x) x)
  ((_ x (f arg ...) rest ...) (-> (f x arg ...) rest ...))
  ((_ x f:ident rest ...)     (-> (f x) rest ...)))
```
A step is `f` or `(f arg ...)`. `(-> s String.trim String.length)` expands to `(String.length (String.trim s))`; `(-> n (+ 1) (* 2))` to `(* (+ n 1) 2)`. For curried list functions whose data argument is last (`List.map f xs`), use `->>`.

**3. Illustration: how `let?` could be written as a macro.** The real `let?` is a core form (03 §6.1) so that diagnostics name `let?` and not a `match` the author did not write, and so that row inference sees one form. The macro below is for teaching and is named `let-result` here; it is not in the prelude.

```
(defmacro let-result
  :usage "(let-result ((x:ident e:expr) ...) body:expr)"
  ((_ () body) body)
  ((_ ((x e) rest ...) body)
   (match e
     ((Ok x)      (let-result (rest ...) body))
     ((Error err) (Error err)))))
```
`(let-result ((a (parse s)) (b (parse t))) (Ok (+ a b)))` expands to two nested `match`es. `err` becomes `err#1`, `err#2`, so a user variable named `err` in `body` is untouched.

**4. State-machine DSL** (nested ellipsis, bracket-kind matching, `splice`)

```
(defmacro machine
  :usage "(machine name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)"
  :literals (state on ->)
  ((_ name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)
   (splice
     (type name (| S ...))
     (type ev-name (| Ev ...))
     (fn step-name ((s : name) (ev : ev-name)) : name
       (match (tuple s ev)
         ((tuple S E) T) ... ...
         (_ s))))))

(machine light light-event light-step
  [Timer Fault]
  (state Red   (on Timer -> Green) (on Fault -> Red))
  (state Green (on Timer -> Red)))
```
Expands to two variant types and one `match` with three arms plus the fallback. An unlisted (state, event) pair stays in the same state. `s` and `ev` become `s#1` and `ev#1`, so a state named `s` is unaffected. `[Ev ...]` MUST be written with `[]`; `(Timer Fault)` is rejected at the use site: "expected `[...]` list, found `(...)`". If every (state, event) pair is listed, the fallback arm is redundant and `total/redundant-arm` (04 §1) is reported with the dual spans of §4.3 pointing into the template; a pair listed twice is reported the same way.

**5. What the core form `property` expands to** (illustration; `property` and `test` are core, 05 §1-2). The compiler lowers `(property "name" ((x gen) ...) body)` to a QCheck test (11 §1.1). A macro-shaped sketch, named `property-sketch` because core names cannot be redefined:

```
(defmacro property-sketch
  :usage "(property-sketch name:expr ((x gen:expr)) body:expr)"
  ((_ name ((x gx)) body)
   (Qcheck.make name gx (lambda (x) body)))
  ((_ name ((x gx) (y gy)) body)
   (Qcheck.make2 name gx gy (lambda (x y) body))))

(property-sketch "rev is an involution" ((xs (Gen.list Gen.int)))
  (= (List.rev (List.rev xs)) xs))
```
Generators are explicit because macros cannot see types. The real lowering emits `QCheck.Test.make ~name gen (fun xs -> ...)` and registers it in the module's test list; `test` is the same shape with a unit thunk. `Qcheck.*` is not a prelude signature; the sketch is illustrative.

**6. A prevented capture (why hygiene saves it)**

```
(defmacro swap!
  :usage "(swap! a:expr b:expr)"
  ((_ a b) (let ((tmp (deref a))) (do (set! a (deref b)) (set! b tmp)))))

(let ((tmp (ref 1)) (other (ref 2)))
  (swap! tmp other))
```
A non-hygienic expander would produce `(let ((tmp (deref tmp))) ...)` where the inner `tmp` captures the user's `tmp`. Here the template `tmp` becomes `tmp#1` and `nl expand` shows `(let ((tmp#1 (deref tmp))) (do (set! tmp (deref other)) (set! other tmp#1)))`, which is correct. Arguments are substituted, not evaluated once: `(swap! (f x) y)` would evaluate `(f x)` twice, so bind arguments to template variables if that matters.

The opposite attempt, intentional capture, does not work:

```
(defmacro aif
  :usage "(aif c:expr then:expr else:expr)"
  ((_ c then else) (let ((it c)) (if it then else))))
```
The template's `it` is `it#1` and is invisible to `then`/`else`, so a user `(aif (find x) (use it) 0)` fails with an ordinary unbound-name error at the user's `it`:

```json
{"code":"type/unbound","message":"unbound identifier it",
 "secondary":[{"span":{"file":"a.nl","line":3,"col":1},
   "label":"macro-introduced binder it is renamed it#1 and is invisible to arguments (in this expansion of aif)"}],
 "fixes":[{"title":"take the name as a parameter: (aif it c then else)","applicability":"hint","class":"structural","edits":[]}]}
```
(Spans abbreviated; full shape in 10 §1.) The definition-time rule 5 is separate: a template that mentions a free `helper` which is unbound where the macro is defined is `expand/unbound-template-id`.

## 8. v0 non-goals

- Procedural macros and user-defined derivers (Tier 3).
- Reader macros or any change to lexing and bracket handling.
- Type-directed macros and any access to type information.
- Macro-generating macros: a `defmacro` whose template contains `defmacro` is `expand/macro-generating-macro`. This is what lets §2.3 avoid scope sets.
- Local macros, macro-defined `sig` or `module` forms, and `syntax-parse`-style fragment classes.

## 9. Close tradeoffs

1. **`x:frag` syntax** is a pick. The alternative `(x :expr)` conflicts with list patterns.
2. **Hygiene scheme.** Rename plus definition-site resolution; macro-generating macros are given up. Switching to sets-of-scopes would allow them.
3. **Deriver names** use `show-T` style (uniform, no `t` special case), which differs from ppx_deriving's bare `show` for a type named `t`.
4. **yojson variant encoding** follows `ppx_deriving_yojson`; `ppx_yojson_conv` differs slightly.
5. **Limits** (128 depth, 100,000 steps) and whether `--raw` is available by default are choices, not requirements.

## 10. Error codes

All are phase `expand` unless noted. The codes `expand/unknown-macro`, `expand/bad-shape`, `expand/hygiene-capture` and `expand/limit` are used as 10 §4 defines them; `bad-shape` covers both "no clause matched" and fragment/bracket mismatches.

| Code | Severity | Meaning | Fix |
|---|---|---|---|
| `expand/unbound-template-id` | error | template identifier unbound at the definition site | define it or take it as a parameter (h) |
| `expand/ellipsis-depth` | error | pattern variable under fewer ellipses in the template than in the pattern | add `...` (m) |
| `expand/missing-usage` | error | `defmacro` without `:usage` | add `:usage "(name arg ...)"`, one call form (h) |
| `expand/usage-shape` | error | `:usage` is more than one form (prose after the call form) | keep the call form only; state the rest as a clause, a type or a test (h) |
| `expand/usage-mismatch` | error | `:usage` does not parse as any clause | fix usage (h) |
| `expand/defmacro-position` | error | `defmacro` not at module top level | move (m) |
| `expand/macro-generating-macro` | error | template contains `defmacro` | remove (h) |
| `expand/core-form-shadowed` | error | binding or defining a core form name | rename (m) |
| `expand/prelude-shadowed` | warning | binding shadows a prelude macro | rename (m) |
| `expand/derive-unknown` | error | unknown deriver name | nearest names from vocab (m) |
| `expand/derive-gadt` | error | deriver on a GADT, private or extensible type | hand-write the function (h) |
| `expand/derive-function-field` | error | function-typed field without `(opaque)` | add `(opaque)` (m) |
| `expand/derive-attr` | error | unrecognised field or constructor attribute | remove or use `key`/`default`/`opaque` (m) |
| `expand/derive-unsupported` | error | a field or argument type the deriver cannot see through: `(ref T)`, `(atomic T)`, `(mutex T)`, `(sendable T)`, a refinement, or an opaque prelude type (`Format.formatter`, `Eio.env`, `Gen.t`, `Yojson.Safe.t`); also a type the deriver does not support | mark the field `(opaque)` (h) |
| `expand/derive-once` | error | a deriver on a once type (03 §4.8) | write borrowed observers by hand (h) |
| `expand/derive-key-dup` | error | two constructors of one variant with the same wire tag, a `(key "wire")` or an unkeyed name | give one a distinct key (m) |
| `type/missing-item` | error | module does not provide a function its `sig` (including `(type t (derive ...))`) requires | add `derive` or define it (m) |

## 11. Known limits

1. **Constructor keys in 02.** A constructor key `(key "wire")` (§3.3) is the last element of a constructor form; the `ctor` production of 02 §3.1 does not list it.
2. **`let?`.** `let?` is a core form (03 §6.1); there is no `let-result` prelude macro.
3. **`when`.** `when` is contextual (02 §6): the guard keyword in a `match` clause, and the prelude macro in expression position.
4. **`:block`.** `:block` matches `(do ...)` only; `{}` has only record and refinement meaning (02 §2).
5. **`Qcheck.make`** (example 5) has no signature in any file; the sketch is illustrative.
6. **Mutable and `ref` fields.** `mutable` fields are allowed and are compared, hashed and printed by their current value; `(ref T)`, `(atomic T)` and `(mutex T)` fields are `expand/derive-unsupported` (mark them `(opaque)`).
7. **Sexp floats are lossy.** `T-to-sexp` writes a `float` with `Float.to_string` (`3.`, 12 significant digits, `ppx_sexp_conv`-compatible), so `T-of-sexp (T-to-sexp x)` is not exact for floats; yojson floats round-trip.
8. **No sexp reader.** The prelude `Sexp` has only `to-string`; there is no `Sexp.of-string?`, so `T-of-sexp` decodes only `Sexp.t` values built in nl.
9. **`gen` and recursion.** §3.4 says recursive and mutually recursive types are supported; for `gen` a mutually recursive group, a recursive record and a variant whose every constructor is recursive (no base case for `sized`) are `expand/derive-unsupported`. Sizes: a recursive occurrence gets half the size (`(self (Gen.half n))`), and size 0 offers only the non-recursive constructors; a `list` or `array` whose element type mentions the type is `(Gen.list-sized f n)`, at most `min 4 n` elements, each generated with size `n / (k + 1)` for `k` elements, so a value's total size is bounded by the size (a rose tree stays small).
10. **Definition-site resolution ignores the defining module's opens.** A template name visible in `M` only through an `(open A)` inside `M` is `expand/unbound-template-id`; write it qualified (`A.x`).
11. **Nested modules and functors (§2.3 known gaps).** A macro of an enclosing module used in a nested module resolves its free names from the use site (capture by a same-named nested binding); macros in functor bodies resolve at the use site, and functor and named-sig signatures get no `(* macro-internal *)` lines.
12. **Self-qualification in nested modules.** 03 §4.5 rejects a module's own name inside its body; a module containing a nested module of the same name as itself or an ancestor cannot refer to that nested module qualified (false positive `type/unbound`; rename it).
13. **`derive` inside a template.** A macro template containing `(derive show)` is rejected as `expand/unbound-template-id`.
