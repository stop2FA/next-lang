# 02. Surface syntax

The surface is s-expressions read by a fixed reader. There is no operator precedence, no indentation sensitivity, and no reader macros. Every program is a sequence of top-level forms.

## 1. Lexical

- Encoding: UTF-8. Identifiers are ASCII in v0.
- Whitespace separates tokens. Newlines are whitespace.
- No comments. A `;` outside a string or character literal is `parse/comment` (10 §4) at its position: "nl has no comments: state it as a type, (requires ..)/(ensures ..), an (example ..) or (test ..); a reason goes in (lint-allow N "..") or (partial "..")" (152 bytes; it names two of the three reason slots of a `.nl` file, `(lint-allow ..)` and `(partial ..)`; the third is `(unsafe_sendable e "..")`). The lexer skips the rest of that line and keeps lexing, so the file's other diagnostics still report; every comment reports its own `parse/comment`, at the `;` that starts it, so a file with k comments gets k diagnostics in one check. `;;;` is no different from `;`, and further `;`s on the rest of a commented line belong to that one comment. A `;` inside a string is text. A comment is unchecked text that goes stale; what it said has a checked home: a type or refinement, a contract (`(requires ..)`, `(ensures ..)`), a runnable `(example EXPR)` (§3.1, 05 §1), or the mandatory reason string of a gated site (`(lint-allow NAME "..")`, `(partial "..")`, `(unsafe_sendable e "..")`, and in a `.nli` `(audit "..")`). A reason string is one line of at most 120 bytes and not empty or only whitespace, at every one of those sites (10 §4); `nl scope` lists every `(lint-allow ..)` reason (10 §3), and `lint/unused-allow` reports one that suppresses nothing (10 §4). Metadata about an example file lives in its directory's `index.tsv` (05 §4), never in the source.
- Brackets: `( )`, `[ ]`, `{ }`. Each kind MUST close with its own kind. The reader preserves the kind.
- Strings: `"..."` with escapes `\" \\ \n \t \r \xHH \u{HHHH}`. Multi-line strings are allowed.
- Characters: `'c'`, `'\n'`, `'\''`, `'\xHH'`.
- Integers: `42`, `-7`, `0x1F`, `1_000`. Floats: `3.14`, `-0.5`, `1e9`, `2.` (a float literal MUST contain `.` or `e`).
- Booleans: `true`, `false`. Unit: `()`.
- Identifiers: `[a-zA-Z_][a-zA-Z0-9_'-?!]*` plus the operator symbols listed in §4. Constructors and module names start with an uppercase letter. Everything else is lowercase.
- Qualified names: `Module.name`, `Module.Sub.Ctor`.
- `:` delimited by whitespace on both sides is the annotation separator token. A `:` attached to an identifier is part of that atom: `:usage` and `:literals` are keyword atoms (macro definitions, 08), `x:expr` is a fragment-annotated pattern variable (08). `|` is a token on its own.
- `...` is a token (macro ellipsis only).

## 2. Reader output

The reader yields a tree of nodes: `Atom` (with a kind: ident, int, float, string, char, bool, unit) or `List` (with bracket kind and children). Every node carries a span (byte range, line/col) and a path (child indices from the top-level form). Paths are what diagnostics report.

`[a b c]` is a list literal in expression and pattern position. `{...}` is a record in expression and pattern position, and a refinement type in type position. These are the only meanings of `[]` and `{}`.

## 3. Grammar

Notation: `form*` zero or more, `form+` one or more, `form?` optional. Terminals in `code`. `x:ident` an identifier. Bracket kinds are literal. In a grammar or rule block of this spec (here, 06 §2.3, 07 §2.2, 11 §6), `;` to end of line annotates the grammar; it is notation of the spec, not nl text, and nl source never carries it (§1). The layout blocks of 11 §5 are host-language text (dune, OCaml) where `;` is spec annotation as in a grammar block, never nl; on a dune line it is also dune's own comment syntax.

### 3.1 Top level

```
program   ::= top*
top       ::= (fn name:ident (param*) : type expr)              ; function; always recursive
            | (fn name:ident (param*) : type attr* expr)        ; with attributes (see 03 §2.2, 04, 06)
            | (val name:ident : type vattr* expr)               ; non-function value
            | (type tyhead tattr* tydef derive?)               ; tattr: 03 §4.8
            | (type tyhead tattr* tydef derive? (and tyhead tattr* tydef derive?)+)   ; mutually recursive types
            | (module Name:ident sig? top*)
            | (functor Name:ident ((X:ident : sigexpr)+) sig? top*)
            | (sig Name:ident sigitem*)                         ; named signature
            | (open Module)
            | (require lib+)                                    ; opam libraries used by this file
            | (import Module.Name (ocaml "path/to/sigfile.nli")?) ; see 11 §6
            | (defmacro name:ident :usage "one call form" (:literals (ident*))? (pattern template)+)   ; see 08 §2
            | (splice top*)                                     ; only as macro output: several top-level forms
            | (test "name" expr)
            | (example expr)                                    ; expr : bool, a test named example Mod:L:C, see 05 §1
            | (test-io "name" expr)                             ; expr : (-> Eio.env bool), see 05
            | (property "name" ((x:ident gen:expr)+) expr)
            | (measure name:ident ((x:ident : type) (k:ident : type)*) : type expr)   ; extra parameters k: see 06 §3
            | (pred name:ident ((x:ident : type)+) pred) | (qualifier name:ident ((x:ident : type)+) pred)   ; see 06 §2.4
            | (invariant ((x:ident : type)) pred)               ; see 06 §7.5
            | (lemma name:ident (param*) attr* expr)            ; a proof: result unit, >= 1 (ensures ..), attr* other than (partial ..) (total/lemma-partial), erased; see 06 §5
            | (sql-queries Import.policy (principal Name:ident)? query+)   ; built SQL queries, below; 03 §4.10 "Built queries"
param     ::= (x:ident : type) | (~x:ident : type)               ; (~x : T): labelled (below)
            | (?x:ident : type) | (?x:ident : type = atom)      ; optional; the default form on a fn only
            | ()                                                ; an anonymous unit parameter (the terminator idiom)
atom      ::= literal | [] | Ctor | () | x:ident                ; a default: a literal, [], a nullary constructor, () or a variable
attr      ::= (partial "reason") | (decreases expr) | (requires pred) | (ensures pred) | (budget int) | (lint-allow NAME "reason") | (affine tyvar+) | (borrow param+)   ; 03 §4.8
vattr     ::= (lint-allow NAME "reason") | (sql-unchecked access|shape "reason")   ; sql-unchecked, 03 §4.10 "Policies"
tattr     ::= once | (lint-allow NAME "reason")                ; any order, at most one once; once, 03 §4.8
tyhead    ::= name:ident | (name:ident tyvar+)
tyvar     ::= ident                                             ; lowercase, declared in tyhead
tydef     ::= (| ctor+)                                         ; variant
            | (record field+)
            | type                                              ; alias
            | (gadt gctor+)                                     ; see 03 §4.4
ctor      ::= Ctor:ident | (Ctor:ident type+)
            | (Ctor:ident (record field+))                      ; inline record: the constructor's only payload, see below
gctor     ::= (Ctor:ident (param*) type)                        ; result type last; nullary: (C () T)
field     ::= (f:ident : type fattr*) | (mutable f:ident : type fattr*)
fattr     ::= (key "name") | (default expr) | (opaque)           ; deriver hints, see 08 §3
            | (lint-allow NAME "reason")                        ; suppresses a field lint, see 10 §4
derive    ::= (derive ident+)
sig       ::= (sig sigitem*)
sigitem   ::= (type tyhead) | (type tyhead tydef) | (val x:ident : type) | (macro name:ident)
            | (type tyhead sendable) | (type tyhead derive)
            | (type tyhead tydef private) | (type tyhead tydef private sendable)   ; tydef a variant or record
            | (measure name:ident ((x:ident : type) (k:ident : type)*) : type)   ; abstract measure, see 06
            | (invariant ((x:ident : type)) pred)               ; on the abstract type named in the binder, see 06
            | (lemma name:ident (param*) (requires pred)* (ensures pred)+)   ; bodiless lemma, see 06 §5
```

A `val` carries `(lint-allow ..)` and `(sql-unchecked KIND "reason")` attributes only (`vattr`, any order, before the body; `sql-unchecked` exempts the val's query literals from an imported SQL policy, except what 03 §4.10 "Escapes" keeps live under `access`, KIND `access` or `shape` (a malformed one or another KIND is `sql/unchecked-reason`; its reason follows `lint-allow`'s rule, `parse/bad-form`); it goes on a top-level `val` bound to an `Sql` or `Mssql` query constructor, at most one per KIND: on any other `val` or a KIND twice it is `sql/unchecked-reason`, and such an attribute is not counted in `trust.sql_unchecked`, 03 §4.10 "Policies"); a `type` carries `(lint-allow ..)` attributes and at most one `once`, in any order (`tattr`), and a second `once` is `parse/bad-form`.

A `(sql-queries ..)` form names a policy item `NAME` of an imported `.nli` as `Import.NAME` (`Notes-db.notes` for `(import Notes-db (ocaml "nli/sql-build-db.nli"))` at the top of the same file) and lists queries in this closed grammar (T-SQL only):

```
query     ::= (query NAME:ident (lint-allow LINT "reason")* statement)   ; a (lint-allow ..) after the statement is accepted too
statement ::= (select (distinct)? from join* (columns item+) (where pred)? (order-by ord+)? (limit INT)?)
            | (count from join* (where pred)?)                   ; one row (n : int)
            | (insert A "table" (values ("col" value)+) (returning "col")?)
            | (update A "table" (set ("col" value)+) (where pred)?)   ; no where: the login table's own row
            | (delete A "table" (where pred)?)                    ; likewise
            | (steps (guard pred)? step+)                         ; one batch of writes
step      ::= (insert ..) | (update ..) | (delete ..) | (as N:ident (insert .. (returning "col")))
            | (insert-select A "table" (("col" value)+) from join* (where pred)?)
from      ::= (from A "table")
join      ::= (join A "table" (on (col A "col") (col B "col"))) | (left-join A "table" (on ..))
item      ::= (col A "col") | (as NAME:ident expr)
expr      ::= (col A "col") | INT | (max (col A "col")) | (min (col A "col"))
ord       ::= (asc (col A "col")) | (desc (col A "col"))
value     ::= (param p:ident) | (text "constant") | INT | null | (now) | (col A "col") | (new N) | (login-id)
pred      ::= (= v v) | (<> v v) | (< v v) | (<= v v) | (> v v) | (>= v v) | (is-null v) | (not-null v)
            | (in v value+) | (and pred+) | (or pred+) | (not pred) | (exists from join* (where pred)?)
```

`A` and `B` are aliases (lowercase identifiers, one per occurrence in a query), `"table"` and `"col"` string literals spelled exactly as the schema snapshot spells them, `INT` a non-negative decimal integer. The form stands at the top level of a file only (in a module, an expression or macro output it is `sql/build-shape`). A file may hold several such forms, of one policy or of several; query names are unique across them, and so are the modules they write (a second `(principal M)` of one `M`, and a query or principal module named like a prelude module, is `sql/build-duplicate`); each form is validated and proved on its own. It is expanded before typing into ordinary items (03 §4.10 "Built queries"), which `nl expand` prints in full. `sql-queries` is a core form (§6, 08 §6) listed once by `nl vocab` with its usage, its clause heads as that entry's examples in `nl vocab --json`; it is not on the core page (§7). `like`, paging (`page`, `offset`), `group by` and every form not above are not supported: such a query stays hand text.

A program is compiled for one **target**, chosen on the command line, not in the source: `--target ocaml|melange` (default `ocaml`) on `nl check`, `emit`, `type`, `audit` and `test` and on `nl serve` (the option `target` of a request; 10 §3). `ocaml` is the native target of every other section. `melange` compiles the same checked program to JavaScript through Melange (03 §4.11, 11 §5); the canonical JSON of a request's options (`Dispatch.opts_json`, the key of the `nl serve` memo) carries `"target":"melange"` for that target only; an ocaml request carries no `target` key. The grammar above is the same on both targets: what a target refuses (a module, a val, a deriver, a library, an `int` literal, the type of `main`) is a diagnostic of the checker (`emit/target-unsupported`, `emit/target-main`, `emit/target-int`; 10 §4), never a different syntax. `nl test` and `--runtime-checks` exist on the ocaml target only (11 §5).

Labels are OCaml's (the application rules are OCaml 5.2's, 03 §4.6). A labelled parameter `(~x : T)` gives a parameter the OCaml label `x`; an optional parameter `(?x : T)` is OCaml's `?x`, and `(?x : T = atom)` gives it a default. The parameter is named `x` in the body, refinements and contracts; its body type is `T` for `~x` and for a defaulted `?x`, and `(option T)` for `?x` without a default. A default is an atom (a literal, `[]`, a nullary constructor, `()` or a variable in scope), typed in the scope of the earlier parameters. `()` in a `fn`, `lambda` or `letrec` parameter list is an anonymous parameter of type `unit` (the terminator idiom: `(fn send-page ((~request : Request.t) (?headers : Header.t) ())  …)`); it prints as the OCaml pattern `()`. `lparam` takes `~x`, `(~x : T)`, `?x`, `(?x : T)` and `()` but no defaults: a default is allowed only on a named `fn`.

Positions. `~x`/`?x` parameters are allowed on `fn`, `lambda` and `letrec` parameters and in an arrow type anywhere a type is written (§3.2): record fields, variant payloads, aliases, nested arrows, `.nli` `val`s. On `measure`, `pred`, `qualifier`, `lemma`, `invariant` and `gadt` constructor parameters they are `parse/bad-form` ("a labelled or optional parameter is allowed only on a `fn`, `lambda` or `letrec` parameter or in an arrow type"). Other `parse/bad-form` cases: a default on a `lambda` or `letrec` parameter ("a default needs a named function; a `lambda` or `letrec` parameter has none"); a default that is not an atom ("a default must be an atom: a literal, `[]`, a nullary constructor, `()` or a variable"); a label that is not an OCaml label (a lowercase identifier that is not an OCaml keyword: no `-`, `?`, `!`): "the label `x` is not an OCaml label: write a lowercase identifier that is not an OCaml keyword". A `_` before the name of a `~`/`?` parameter in a `fn`, `lambda` or `letrec` marks the binder unused without changing the label: `(~_sw : T)` has label `sw` and binder `_sw` (so warning 27 stays silent), the label is checked after the `_` is stripped (`~_type` is refused as above), and `~_` alone is `parse/bad-form` ("a labelled parameter needs a name after `_`"); a call-site `~_x:` and a sig item or `.nli` `val` type keeps the label `_x`.

Call arguments (`arg`, §3.3). `~x:e` labels an argument, `~x` is the pun `~x:x`, `?x:e` passes an option to an optional parameter and `?x` is the pun `?x:x`. The lexer splits a word that starts with `~` or `?` and has a `:` at the first `:` (`~x:a` is the tokens `~x:` and `a`; `~x: e` is the same); `~x` and `?x` alone are atoms. A label token is legal only directly inside an application's argument list; elsewhere it is `parse/bad-form` ("`~x:` labels an argument; write it inside the call: (f ~x:e)"); at the end of an argument list "`~x:` needs an argument"; a label written twice in one call "label `~x` given twice". Arguments may be written in any order, optionals may be omitted and a labelled function may be partially applied or passed as a value; 03 §4.6 gives the typing, 06 the contracts, 11 §5–§6 the emission.

A `private` type item publishes its variant or record definition but keeps construction to its own module: the `.mli` prints `type t = private …` (11 §5), and code outside the module may match its constructors and read its fields but not build or update a value, assigning a mutable field included (`type/private-ctor`); inside the defining module or file nothing changes. A module whose type is private outside it does not match a functor parameter signature that defines that type without `private` (`type/mismatch` at the application, "type t is private here, but its signature defines it without private"), since the functor body could construct it; an abstract or `private` parameter type accepts it. `private` on an abstract type, an alias or a `gadt` is `parse/bad-form` ("`private` needs a variant or record definition: (type tyhead tydef private)").

An inline record constructor carries a record as its only payload, `(type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string)))))`, and is emitted as an OCaml inline record (`| Rejected of { stdout : string; stderr : string }`, 11 §5). The constructor is built with the record expression under it, `(Rejected {stdout out stderr err})`, and matched with the record pattern, `(Rejected {stdout stderr})` (each listed field bound to its own name, unlisted fields ignored), or with `(Rejected _)`. The same constructor form is allowed in a `(sig ..)` type item. The parser's shape for a constructor is "expected Ctor or (Ctor type+) or (Ctor (record (f : type)+))" (`parse/bad-form`, 10 §4). v0 restrictions, each `parse/bad-form` (10 §4): the record is the constructor's only payload; its fields are plain (no `mutable`, no refinement); a type holding such a constructor takes no `(derive ..)`; the form is not allowed in a `gadt` constructor nor in a `.nli` type item. The payload is not a value: anything else done with it is `type/inline-record` (03 §4.2).

A `(lemma ..)` takes the attributes of a `fn` other than `(partial ..)` (a lemma must be total: `total/lemma-partial`), at least one parameter and at least one `(ensures ..)`; its result type is `unit` and is not written. It is called only as a statement (06 §5), its arguments are atoms, and it emits nothing. A `.nli` file may hold the bodiless form too (11 §6); it is then an assumption, counted in the trust report.

An `(example EXPR)` is a top-level form wherever a `test` may stand. `EXPR` is typed and run under exactly the rules of a `test` body: type `bool`, the file's lints, refinements and trust, and whatever the surrounding file can reach. It is not effect-free by construction: no purity analysis runs, so an example may call an `(effect ambient)` prelude item (`prerr_endline`, `Secret.of-env?`) or an imported user `.nli` function, as a test may; what it cannot do is name a capability it was never given (no `Eio.env` is in scope), so behaviour that needs one is stated as a `test-io` or an OCaml unit test instead. An example must be able to fail: one whose result is the literal `true` in every tail (through `let`, `letrec`, `if` branches, `match` arms, the last form of a `do`, and `(: e T)`, literal booleans folded through `and`, `or` and `not`) is `parse/bad-form` "an example must be able to fail: its result is always true" (10 §4), in a `.nl` file and in a prelude `.nli`. It lowers to a test named `example Mod:L:C`, the file's module name (not the path on the command line) and the form's position, so `nl test` runs it beside the `test` forms (05 §1), `nl scope` counts it under `tests.example` (10 §3) and `nl sig` lists it under the definition it follows (10 §3). An example a macro produces is named by the position of the outermost macro call written in the file (the use site), so two uses of one macro give two names; a second, third … example produced by one call is named `example Mod:L:C.2`, `.3` …. Two tests, properties, `test-io`s or examples of one file with the same name are `parse/bad-form` "duplicate test name: NAME" at the second (10 §4). Under `--target melange` it is dropped as a `test` is (11 §5). A prelude `.nli` holds the same form as an item (11 §6); a user `.nli` may not (`parse/bad-form` "examples are prelude-only"; 09 §3.17).

A `.nli` item carries attributes in a fixed order (11 §6): `(val f : T (shim "Path")? ((catch) | (catch string) | (catch cspec+))? (paid n)? (partial)? (effect ambient)? (pure)? (countable)? (affine tyvar+)? (borrow param+)? sendable? (audit "reason")? (target ocaml|melange)?)`; a `type` item takes `once? (shim "Path")? (phantom tyvar+)?` in the same order (11 §6, typestate). A prelude `.nli` may also hold `(example EXPR)` items between its `val`s and `type`s (11 §6). `(catch)` declares that the OCaml value may raise: nl sees its result as `(option T)`, or as `(result T string)` with `(catch string)`, and the emitter wraps each call (11 §6); a typed catch row `(catch Tag…)`, each `cspec` a known tag such as `Not_found` or a path tag `(Tag "Ocaml.Path.Exn")`, declares `(result T (| Tag…))` and turns exactly the named exceptions into those tags (11 §6). `(paid n)` (n a positive int literal, `(paid)` alone is `(paid 1)`) marks a value whose every call is charged n units of its `~quota : Quota.t` argument before the shim runs (03 §4.13, 11 §6). `(shim "…")` on a `val` is a plain dotted path or a parenthesised operator (07 §6); on a `type` item it is one line of OCaml type text without a double quote, an applied type expression included (`(shim "Eio_unix.Process.mgr_ty Eio.Resource.t")`, `(shim "[ `A | `B ] Eio.Resource.t")`), and a path in it whose head is forbidden (`Nl_rt`, `Nl_rt_eio`, `Atomic`, 07 §6) is refused as for a `val`. A multi-segment `(import …)` whose first segment names a prelude module (`(import Eio.Path …)`, `(import String.Sub …)`) is `parse/bad-form` (10 §4): the prelude grows by editing it, never by a user import.

A sibling OCaml file. In project mode (`nl emit --out`), for each `(import X (ocaml "x.nli"))` a file `x.ml` and a file `x.mli` that sit beside `x.nli` (resolved as the import path is, against the importing file's directory) are copied into `src/` unchanged, so an `.nli` over generated OCaml builds without the user copying it. A missing sibling is not an error (the module may come from a library), and a sibling named like the program's own module is not copied over it. A build error that lands in a copied file is reported at the user's original path and line, not at the emitted module (11 §6). Module mode (`--module`) copies nothing.

### 3.2 Types

```
type      ::= int | float | string | char | bool | unit
            | tyvar                                             ; declared or single lowercase letter
            | name:ident | Module.name                          ; nullary type constructor
            | (name:ident type+) | (Module.name type+)          ; applied type constructor: (list int), (Hashtbl.t string int)
            | (tuple type type+)
            | (-> argty+ type)                                  ; (-> a b r) = a -> b -> r; labels allowed at any depth
            | (sendable type)                                   ; grade constraint on any type; on an arrow fixes its mode, see 07
            | (iarray type)                                     ; immutable array
            | (result type errrow)                              ; see 03 §6
            | {x:ident : type | pred}                           ; refinement, see 06
            | (ref type) | (array type) | (atomic type) | (mutex type) | (domain_local type)
argty     ::= type | (x:ident : type)                           ; named arg: later components may mention x (06)
            | (~x:ident : type) | (?x:ident : type)             ; labelled / optional (§3.1), in any arrow of any type; names x as (x : type) does; (?x : T) is OCaml's ?x:T ->
errrow    ::= type                                              ; closed: any type, usually a variant
            | (| ErrCtor+)                                      ; closed error row
            | (| ErrCtor+ ..)                                   ; open error row; appears only in diagnostics/`nl type` output, never written by users
```

An open error row `(| ErrCtor+ ..)` is printed by diagnostics and `nl type` only; the parser has no production for it, so one written in source is `parse/bad-form` ("malformed `error row`: expected (| ErrCtor+) where ErrCtor is C or (C type+)").

Built-in constructors: `list`, `option`, `result`, `ref`, `array`, `atomic`, `mutex`, `domain_local`, `tuple`, `->`.

The prelude also declares the opaque types `Req.text`, `Html.t`, `Url.t` and `Secret.t`; each is `string` to OCaml and a distinct nominal type to nl (03 §4.7).

### 3.3 Expressions

```
expr      ::= literal | x:ident | Module.x | Ctor | (Ctor expr+)
            | (Ctor {f:ident expr f:ident expr ...})            ; an inline record constructor (§3.1)
            | (f:expr arg+)                                     ; application, curried, strict left-to-right
            | (op expr+)                                        ; operators are ordinary functions, see §4
            | [expr*]                                           ; list literal
            | (tuple expr expr+)
            | {f:ident expr f:ident expr ...}                   ; record: alternating field name and value, no inner brackets
            | {r:expr with f:ident expr f:ident expr ...}       ; functional update
            | (. expr f:ident)                                  ; field access; a label may be dotted, M.f (03 §4.2)
            | (lambda (lparam*) expr)                           ; (lambda () e) is typed as e but emitted fun () -> e (09 §3.5: known defect); write (lambda (()) e)
            | (let (bind+) expr)                                ; sequential; later binds see earlier
            | (let? (bind+) expr)                               ; Result bind; see 03 §6
            | (letrec ((f:ident (lparam*) expr)+) expr)         ; local recursive functions
            | (if expr expr expr)
            | (match expr clause+)
            | (parallel expr (x:ident expr)+ expr)              ; (parallel pool (a e1) (b e2) body), see 07
            | (do expr+)                                        ; sequence; all but last MUST be unit
            | (: expr type)                                     ; annotation
            | (set! expr expr) | (deref expr)                   ; refs, see 03 §7
            | (assert pred) | (assume pred) | (unreachable)     ; see 06
            | (todo "msg")                                      ; any type; runtime failure; warning
            | (unsafe_sendable expr "reason")                   ; see 07
lparam    ::= x:ident | (x:ident : type) | ~x:ident | (~x:ident : type)
            | ?x:ident | (?x:ident : type) | ()                 ; no defaults on lambda/letrec
arg       ::= expr | ~x:expr | ~x | ?x:expr | ?x   ; `~x:` is one token, the label, then the argument expression; ~x:e labelled, ~x = ~x:x, ?x:e passes an option, ?x = ?x:x
bind      ::= (x:ident expr) | (pat:pattern expr)               ; irrefutable patterns only
clause    ::= (pattern expr) | (pattern (when expr) expr)
literal   ::= int | float | string | char | true | false | ()
```

In `(do e1 .. en)` every expression but the last is checked against `unit` (`type/mismatch` "expected unit, found int" for an `int`), and the form has the type of `en`. A `lambda` or `letrec` parameter takes no default; a default is allowed only on a named `fn` (§3.1). A `let` binding's pattern is irrefutable: a refutable one is `total/refutable-let` ("`let` pattern may fail to match; use `match`").

### 3.4 Patterns

```
pattern   ::= _ | x:ident | literal
            | Ctor | (Ctor pattern+)
            | (Ctor {f:ident+}) | (Ctor _)                      ; the payload of an inline record constructor (§3.1)
            | [pattern*]                                        ; fixed-length list
            | (:: pattern pattern)                              ; cons
            | (tuple pattern pattern+)
            | {f:ident+}                                        ; record: binds each listed field to its own name; unlisted fields are ignored
            | (as pattern x:ident)
            | (or pattern pattern+)
            | (: pattern type)
```

Record patterns bind field names only and MAY list a subset of the fields. To destructure a field further, bind it and match again.

## 4. Operators

Operators are ordinary prefix functions. No infix anywhere.

| Group | Names | Types |
|---|---|---|
| int | `+ - * / mod` | `(-> int int int)`; `/` and `mod` require a nonzero divisor (06) |
| float | `+. -. *. /. **` | `(-> float float float)` |
| comparison | `= <> < <= > >=` | polymorphic over comparable types only (03 §5) |
| bool | `and or not => <=>` | `and`/`or` take 2 or more args and short-circuit; `not` unary; `=>` implication and `<=>` iff are binary and strict (usable in predicates, 06) |
| string | `^` | concat |
| list | `:: @` | cons, append |
| unary | `neg negf` | `(neg x)`; `-7` is a literal, `(- 7)` is an error |

`(- a b)` is subtraction. `(- a)` is an arity error with a fix suggesting `(neg a)`.

## 5. Canonical form

`nl fmt` produces the canonical layout: one top-level form per block separated by a blank line, 2-space indentation, closing brackets on the last line of the form, `match` clauses one per line, `gadt` constructors (two or more) one per line with the first on the `(gadt` line and the rest indented two columns below it, `let` bindings one per line, lines at most 100 columns. The formatter is idempotent and MUST NOT change the tree. A file with a parse error is refused and left unchanged: a commented file reports `parse/comment` (§1) and exits 1, so there is no comment for the formatter to place. Agents SHOULD run `nl fmt` before `nl check`; `nl check --fmt-check` fails on non-canonical input.

## 6. Reserved words

Core forms (cannot be bound as values): `fn val type module functor sig open require import defmacro splice test test-io property example measure qualifier pred invariant lemma lambda let let? letrec if match do parallel set! deref assert assume unreachable todo unsafe_sendable tuple record gadt derive with as or and not mutable sendable sql-queries`.

`when` is not reserved: `(pat (when c) body)` inside a `match` clause is positional syntax (a three-element clause whose second element is a two-element `(when c)` form); in expression position `when` is the prelude macro.

Prelude macros are bound names and MAY be shadowed with a warning: `when unless cond -> ->> fail`. `(fail C a ...)` expands to `(Error (C a ...))`.

## 7. One-page summary (what `nl vocab --core` prints)

```
nl in one page. S-expressions. () forms  [] lists  {} records/refinements. No comments: say it as a type, contract or test
(fn name ((x : T) (y : U)) : R body)            top-level fn, recursive, curried
(fn f ((n : int)) : int (decreases n) body)     recursion: structural, or decreases e [each recursive call: 0 <= e' < e], or partial "reason"
(val name : T expr)                           top-level value
(type t (| A (B int string) C))               variant, constructors Capitalised
(type (t a) (| Leaf (Node (t a) a (t a))))    parametric
(type p (record (x : int) (y : int)) (derive show eq))
(module M (sig (type t) (val f : (-> t int))) (type t int) (fn f ((v : t)) : int v))
sigs:   first form (sig Name ..) = the FILE sig (.mli), else sig inline in a module, later (sig Name ..) = a named sig
(sig NAME (type t) (val zero : t))            named signature, used as X : NAME
(functor F ((X : NAME)) (sig (val z : X.t)) (val z : X.t X.zero))   functor over a signature
(module N (F Arg))                            apply a functor
(import M (ocaml "f.nli"))                    bind an OCaml module through its interface file
types:  int float string char bool unit a (list T) (option T) (result T E) (tuple T U) (array T) (-> A B R) {x : int | (<= 0 x)}
expr:   (f a b)  (+ a b)  (and a b)  (or a b)  (not a)  [1 2 3]  (:: x xs)  (@ xs ys)  (tuple a b)  {x 1 y 2}  {r with x 3}  (. r x)
        (lambda ((x : T)) body)  (let ((x e) (y e2)) body)  (if c a b)  (do e1 e2)     no && || infix: prefix only
        (match e (pat body) (pat (when c) body) ...)
        (let? ((x (may_fail)) (y (also_may_fail))) (Ok (+ x y)))     first Error returns
        (Some v) None (Ok v) (Error e)   "str" 'c' 42 3.0 true ()   a ";" outside a string is parse/comment
pat:    _ x 42 "s" (Some x) None (Ok x) (Error e) (B n s) C [] [a b] (:: h t) (tuple a b) {x y} (as p n) (or p q)
errors: (result T (| NotFound (Invalid string)))    closed error row: a match on (Error NotFound) must be exhaustive
test:   (test "name" (= (f 1) 2))  (example (= (f 1) 2))  (property "rev" ((xs (Gen.list Gen.int))) (= (List.rev (List.rev xs)) xs))
refine: {i : int | (< i (alen a))}  (fn f (..) : R (requires p) (ensures (> result 0)) body)  (measure m ((x : T)) : int (match x (pat e) ..))
        len alen slen: measures, predicates only ({..| (< i (len l))}, requires, ensures, assert), in code: List.length Array.length String.length
        (/ a b) (mod a b) need (<> b 0) proven, else (div? a b) : (option int)   (assert p)  (unreachable) for an arm the refinement rules out
        business ints: bound them {c : int | (and (<= 0 c) (<= c 1000000))} so + and * stay exact, (* a b) allowed in ensures/measures
        nl check --strict: warns on 2+ bools in a record/fn (use a variant) and unbounded ints named qty/price/count/...
par:    (Par.with_pool env n (lambda ((pool : Par.pool)) body))  (Par.map pool f l)  (parallel pool (a e1) (b e2) body)
stdlib: (List.map f l) (List.stable_sort compare l) (String.length s) (Int.to_string n) (Option.map f o) ...  partial fns return option/result
names:  f? returns option/result (List.hd? l) (Char.chr? n), f! needs its proof (Array.get! a i needs 0 <= i < (alen a))
string: (^ a b)  (String.concat sep l)  (String.map f s)  (String.to_list s)  (String.of_list l)
array:  (Array.of_list [1 2]) (Array.make n x) (Array.get? a i) (Array.length a)
quant:  (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))  (exists ((x : T)) l p)  (sum ((x : T)) l e)     over lists, in contracts
lemma:  (lemma name ((l : (list T))) (requires p) (ensures q) body)     proved once, call (name l) as a non-last do element, erased
fold:   proofs do not see through List.fold_left: write structural recursion with an ensures, or a measure
```
