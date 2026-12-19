type phase = Parse | Expand | Type | Once | Sql | Route | Regex | Https | Ui | Phase_error | Refine | Send | Total | Test | Emit | Build | Lint | Internal
type severity = Error | Warning | Note

let all : (string * phase * severity * string) list =
  [ ( "parse/unbalanced-paren", Parse, Error,
      "Brackets must nest and match so that every form has one unambiguous extent and path." );
    ( "parse/bad-literal", Parse, Error,
      "Number, string and char literals have a fixed lexical grammar; a malformed one has no value." );
    ( "parse/unexpected-atom", Parse, Error,
      "A top-level item must be a form (a list); a bare atom has no meaning there." );
    ( "parse/duplicate-binder", Parse, Error,
      "A pattern may bind each name once; a repeated name would make the binding ambiguous." );
    ( "parse/not-canonical", Parse, Error,
      "Canonical layout makes diffs and agent edits predictable; the formatter output is the single accepted form." );
    ( "parse/bad-form", Parse, Error,
      "The form does not match the shape its head requires." );
    ( "parse/reserved", Parse, Error,
      "`once` is the type attribute that marks an affine type (typestate); a type, type variable or alias target of that name in a type head would be read as the attribute." );
    ( "parse/comment", Parse, Error,
      "nl source carries no comments: a comment is unchecked text that goes stale; say it as a type, a contract, an (example ..) or (test ..), or a reason string." );
    ( "expand/missing-usage", Expand, Error,
      "Every macro needs :usage, one call form that agents can discover and copy; nl vocab prints it as the macro's example." );
    ( "expand/usage-shape", Expand, Error,
      "A macro's :usage is exactly one form; prose after it is a comment by another name." );
    ( "expand/ellipsis-depth", Expand, Error,
      "A pattern variable matched under N ellipses must be used under at least N ellipses in the template; otherwise it has no single value to substitute." );
    ( "expand/macro-generating-macro", Expand, Error,
      "A macro template may not contain a defmacro; macros that define macros make expansion order and hygiene unpredictable." );
    ( "expand/usage-mismatch", Expand, Error,
      "The :usage example of a macro must match one of its clauses, so documentation cannot drift from the definition." );
    ( "expand/unbound-template-id", Expand, Error,
      "A lowercase identifier in a template must be a pattern variable, a template binder, or bound at the definition site; otherwise the expansion would refer to nothing." );
    ( "expand/bad-shape", Expand, Error,
      "The defmacro form, a clause, or a pattern does not have the required shape." );
    ( "expand/defmacro-position", Expand, Error,
      "defmacro is only allowed as a top-level item." );
    ( "expand/core-form-shadowed", Expand, Error,
      "Core forms are fixed syntax; binding or defining one of their names would make the form ambiguous." );
    ( "expand/prelude-shadowed", Expand, Warning,
      "The binding hides a prelude macro of the same name in its scope; uses of the name there no longer expand." );
    ( "expand/unknown-macro", Expand, Error,
      "A macro is visible outside its module only if the module's sig lists it as (macro name)." );
    ( "expand/limit", Expand, Error,
      "Expansion is bounded (128 nested expansions per form, 100,000 steps in total) so that it always terminates; exceeding a bound is an error, never silently accepted." );
    ( "expand/bad-form", Expand, Error,
      "A (lint-allow NAME \"reason\") attribute names one of the suppressible lints, bool-pair, unrefined-int, phantom-alias, float-money, float-time, shell-argv, secret-literal, default-on-parse-failure, catch-discarded-at-init, silent-drop, vacuous-guard, variant-eq, float-eq, epsilon-compare, wildcard-sum-arm, sentinel-zero, unused-field, float-clock, sql-like-param, sql-write-reads, sql-blind-write, sql-status-write, ui-wildcard-action, unkeyed-response, unkeyed-write, duration-compare, ui-impure-update, ui-update-root, unbounded-global-table, unbounded-read, request-keyed-table, nested-lock, split-critical-section, flight-reentrant, quota-per-call or consume-once, and gives a string reason; any other form would silently suppress nothing." );
    ( "expand/hygiene-capture", Expand, Error,
      "Stripping hygiene marks would make two distinct bindings share a name, so the raw output would not be a faithful program." );
    ( "expand/derive-unknown", Expand, Error,
      "Derivers are compiler built-ins with fixed names (show eq compare hash yojson sexp gen of-req-json to-req-json route-params sql-params sql-row sql-conflict); any other name in a derive clause generates nothing." );
    ( "expand/derive-gadt", Expand, Error,
      "Derived code needs one uniform recursion shape, which GADTs and existential types do not have; write the function by hand." );
    ( "expand/derive-function-field", Expand, Error,
      "Functions cannot be printed, compared, hashed or serialised, so a function-typed field must be marked (opaque) to be skipped." );
    ( "expand/derive-attr", Expand, Error,
      "Derivers understand only the field attributes (key \"name\"), (default expr) and (opaque); anything else would be silently ignored." );
    ( "expand/derive-once", Expand, Error,
      "A derived function (show, eq, compare, hash, a codec, a generator) uses its argument freely, so it cannot take a once value; write borrowed observers by hand." );
    ( "expand/derive-key-dup", Expand, Error,
      "Two constructors of one variant with the same (key \"wire\") would decode the same tag to either; keys, and the names of unkeyed constructors, must be distinct on the wire." );
    ( "expand/derive-unsupported", Expand, Error,
      "A deriver cannot see through references, atomics, mutexes, sendable wrappers, refinements or opaque prelude types; mark such a field (opaque) or write the function by hand." );
    ( "total/refutable-let", Total, Error,
      "let and let? bindings must be irrefutable; a pattern that can fail to match needs a match with an arm for the failure." );
    ( "total/nonexhaustive", Total, Error,
      "Every constructor of the scrutinee type must be handled or covered by a wildcard." );
    ( "total/redundant-arm", Total, Error,
      "An arm whose pattern is covered by the unguarded arms before it can never run; it usually signals a mistaken pattern or arm order." );
    ( "error/row-nonexhaustive", Phase_error, Error,
      "A match on a result must cover every constructor in its error row, or forward the rest with a catch-all." );
    ( "internal/ice", Internal, Error,
      "The compiler failed unexpectedly; this is a bug in nl, not in the program." );
    ( "type/mismatch", Type, Error,
      "A branch must have the type the context requires; the found type is not it." );
    ( "type/once-mismatch", Type, Error,
      "Once-ness is part of a type's interface: a signature's once type is implemented by a once definition and only by one, and a functor parameter's once type is matched by a once argument type and only by one." );
    ( "once/in-container", Type, Error,
      "A once value is used at most once; a container (list, array, ref, a non-once record or variant, a user type that is not once) can hold or hand out many uses, so only option, result, tuples, Outcome.t and once types may hold one." );
    ( "type/unbound", Type, Error,
      "Every name must be bound by a definition, a pattern, a parameter or the prelude before it is used; this one is bound nowhere in scope." );
    ( "type/unknown", Type, Error,
      "In an nl file only single-letter lowercase names are implicitly quantified type variables; any other lowercase name in type position must be a declared type, so an unknown one is most likely a typo. In an imported .nli every unapplied lowercase name the file does not declare (a builtin aside) is a type variable. A type definition may name no type variable outside its head, in either kind of file." );
    ( "type/arity", Type, Error,
      "A function, constructor or type is applied to exactly the number of arguments it declares; unary minus is spelled (neg a), not (- a)." );
    ( "type/occurs", Type, Error,
      "A type cannot contain itself; the expression would need an infinite type such as a = (-> a b)." );
    ( "type/missing-field", Type, Error,
      "A record construction lists every field of exactly one record type, once; field names select the record type, so an unknown name has no meaning." );
    ( "type/mixed-qualifier", Type, Error,
      "One qualified label qualifies a whole record construction, update or pattern, so two different module qualifiers in one listing name no single record type." );
    ( "type/label-shadowed", Type, Warning,
      "A record label in scope is shadowed by a later field declaration or (open ..), so the unqualified name now selects the later record; resolution stays by scope (latest wins, never by type), and (. r M.f) reaches the other field." );
    ( "type/inline-record", Type, Error,
      "An inline record constructor's payload exists only under its constructor: it is built as (C {f e ..}) and matched as (C {f ..}) or (C _), never bound, passed or updated as a value." );
    ( "type/ambiguous", Type, Error,
      "A top-level value whose expression is not a syntactic value cannot be polymorphic (value restriction), so every type variable in its type must be fixed by an annotation." );
    ( "type/not-comparable", Type, Error,
      "Polymorphic equality and ordering are rejected on functions, mutable data, atomics, mutexes and abstract types, where structural comparison is meaningless or breaks abstraction; compare a projection or derive eq/compare." );
    ( "type/missing-item", Type, Error,
      "A module with a signature must define every value, type and macro the signature lists; the signature is the module's contract, so a missing item would leave its users with nothing to call." );
    ( "type/gadt-existential", Type, Error,
      "v0 GADTs have no existential constructors: every argument type variable is fixed by the result type, so matching never invents a type the arm cannot name." );
    ( "type/gadt-result-head", Type, Error,
      "A GADT constructor builds the type being defined; only its indices vary, one per parameter of the type head." );
    ( "type/gadt-refined-index", Type, Error,
      "Index equalities are solved by the unifier and never reach SMT (06 §7.2); a refinement in an index would be erased without being checked." );
    ( "type/gadt-phantom-index", Type, Error,
      "A shim type declared with (phantom ..) is one OCaml type whatever its phantom arguments say, so a GADT match could not refine it; it may not be an index." );
    ( "type/gadt-not-abstract", Type, Error,
      "A GADT match adds type equations that hold only in its arm, and nl adds them only on the locally abstract type variables of a top-level fn's annotation (03 §4.4), so they cannot leak. A match cannot refine an index that is a concrete or abstract type (a sig-abstract type, a functor parameter's type), a scrutinee of unknown type (annotate it), or a match outside such a fn (a lambda, a letrec, a non-fn val)." );
    ( "type/escape", Type, Error,
      "A type that exists only inside one match arm, or a locally abstract type of one function, would leave its scope: through the match's type, an enclosing local, or an error-row payload, which is file-wide." );
    ( "type/private-ctor", Type, Error,
      "A private type's values are built only by its own module (OCaml `type t = private ...`); outside it they can be matched and read but not constructed." );
    ( "type/optional-unerasable", Type, Error,
      "An optional parameter is dropped when a call omits it, which OCaml decides by seeing a later positional argument; with none after it the call could never omit it. Add a positional parameter after the optional ones, usually `()`." );
    ( "type/unknown-label", Type, Error,
      "A labelled argument `~x:e` or `?x:e` names a parameter of the callee: it fills the first parameter of the callee's arrow labelled `~x` or `?x` that no other argument fills, and `?x:e` passes an option only to an optional parameter. A label the callee does not have names nothing." );
    ( "error/row-open-in-sig", Phase_error, Error,
      "Top-level fn and sig items state a closed error row; a body that can produce a tag the signature does not list would make the row open, so the signature must list every tag." );
    ( "error/row-payload-mismatch", Phase_error, Error,
      "Row tags are structural: a tag is identified by its name and payload type, so every use of one tag in a file carries the same payload type." );
    ( "error/ctor-clash", Phase_error, Error,
      "A name cannot be both a constructor of a declared variant type and an error-row tag in one file; the two would be indistinguishable in patterns." );
    ( "error/unused-tag", Phase_error, Warning,
      "A declared error row lists a tag the body can never produce; callers would have to handle an error that cannot happen." );
    ( "error/string-row", Phase_error, Warning,
      "(result T string) is allowed for quick code, but a string error cannot be matched exhaustively; strict mode asks for a typed error row." );
    ( "type/ambient", Type, Warning,
      "A call to or reference of an (effect ambient) item of an imported .nli performs IO without a capability; reported only under --strict." );
    ( "lint/bool-pair", Lint, Warning,
      "A record, constructor or function with two or more bool fields or parameters has 2^n states, usually few of them valid; a variant whose constructors are the valid combinations makes the invalid ones unrepresentable. Reported for type declarations by default, for fn parameters under --strict; suppress with (lint-allow bool-pair \"reason\")." );
    ( "lint/unmarked-request", Lint, Warning,
      "A .nli val from a request library (Cohttp, Cohttp_eio, Http, Uri, Dream, Httpaf, Piaf, Cgi) whose result mentions plain string hands request-derived text to the program unmarked, so no gate counts it; declare it Req.text. Default on; not suppressible (an .nli item has no lint-allow slot)." );
    ( "lint/phantom-alias", Lint, Warning,
      "An alias (type (t p) body) whose parameter p does not occur in body makes (t a) and (t b) the same type, so a phantom index checks nothing; make t abstract in a sig to keep the index. Records, variants and gadts are unaffected. Default on; suppress with (lint-allow phantom-alias \"reason\")." );
    ( "lint/unrefined-int", Lint, Warning,
      "A bare int record field or parameter whose name suggests a bounded quantity (qty, price, count, ...), or any bare int in a record that already refines another field, is unbounded: + and * on it may wrap, so proofs about it fail. Reported for record fields by default, for fn parameters under --strict; a name heuristic. Suppress with (lint-allow unrefined-int \"reason\")." );
    ( "lint/float-money", Lint, Warning,
      "A float record field or parameter whose name is a money or quantity word (price, amount, total, cost, fee, balance, qty, shares, ...) carries no fact: floats round and cannot be refined as money. Use Decimal.ticks, Decimal.cents or Decimal.micros. Reported for record fields by default, for fn parameters under --strict; a name heuristic. Suppress with (lint-allow float-money \"reason\")." );
    ( "lint/float-time", Lint, Warning,
      "A float or bare int record field or parameter whose name is a time word (time, timestamp, ts, at, created, updated, expires, deadline, ttl, timeout, elapsed, since, until, epoch, mtime, ...) is a bare number: no unit, zone or source. Use Instant.t for a point and Duration.t for a length. Reported for record fields by default, for fn and sig val parameters under --strict; where it fires, lint/unrefined-int is skipped for the name; a name heuristic. Suppress with (lint-allow float-time \"reason\")." );
    ( "lint/ambient-clock", Lint, Warning,
      "A user .nli val bound (by its shim, or its import path and name) to an OCaml value that reads the host clock (Unix.time, Unix.gettimeofday, Unix.localtime, Unix.mktime, Unix.times, Sys.time, Ptime_clock.now, Mtime_clock.now, Js.Date.now, ...) without (effect ambient) hides ambient IO behind a pure-looking signature. Mark it (effect ambient), or take an Eio.clock and call Eio.Clock.now. Default on; not suppressible (an .nli item has no lint-allow slot; the fix is the attribute)." );
    ( "lint/sql-like-param", Lint, Warning,
      "In a Sql.read-query or Sql.write-query text, the pattern after like, ilike or similar to is one operand or an || chain of them (placeholders, literals, columns or quoted identifiers, ::casts allowed); every placeholder in it is a LIKE pattern unless an escape clause follows the chain, a bare like @p included: a % or _ in the value matches anything. Escape the value with Sql.escape-like and add escape '\\' after the pattern. Suppress with (lint-allow sql-like-param \"reason\")." );
    ( "lint/sql-write-reads", Lint, Warning,
      "A Sql.write-query text with no insert, update, delete or other write keyword reads: use Sql.read-query, which a read-only connection may run. Suppress with (lint-allow sql-write-reads \"reason\")." );
    ( "lint/sql-blind-write", Lint, Warning,
      "Sql.exec of a bare insert, update, delete or merge (an inline text, a same-file val or a (countable) .nli query), or Mssql.exec of one with no output clause, returns no rows, so the count of rows changed is lost and a write that matched nothing looks like success; use Sql.exec-count (Mssql.exec-count), or add returning (output) and count the rows. Suppress with (lint-allow sql-blind-write \"reason\")." );
    ( "lint/sql-status-write", Lint, Warning,
      "An Sql.write-query or Mssql.write-query text whose update sets a status column (status, or a name ending in _status or -status) with no mention of that column in its where clause (outside a subquery) moves a row from whatever state it is in: a finished row can be moved back. Add the expected state to the where clause and treat a count of 0 as stale. Suppress with (lint-allow sql-status-write \"reason\")." );
    ( "lint/connect-in-test", Lint, Warning,
      "A test-io body reaches one of sixteen vals (Deploy.select; Sql.connect, Sql.connect-read-only, Sql.pool, Sql.pool-read-only, Sql.pool-lazy, Sql.pool-read-only-lazy, Sql.config-of; Mssql.connect, Mssql.connect-read-only, Mssql.pool, Mssql.pool-read-only, Mssql.config-of; Https.client-of-env, Https.install, Https.trust-of-env) or a user .nli val shimmed to one of their OCaml names or to five more runtime entry points (Nl_rt.Deploy.select_with, Nl_rt_sql.config_of_with, Nl_rt_mssql.config_of_with, Nl_rt_mssql.connect_via, Nl_rt_mssql.pool_via), twenty-one OCaml names in all, itself or through same-file fns up to 3 deep: a test that connects runs against whatever database the environment names, or a real HTTPS host (Https.Test.client and Https.Test.install are the doubles; Https.send and Https.client-of-net alone do not fire). Tests run against fakes and pure parts; connect in main. Default on; not suppressible (a test has no lint-allow carrier, and the connection is the hazard)." );
    ( "lint/deploy-fallback", Lint, Warning,
      "A fallback for a failed Deploy.select uses production: the Error (or catch-all) arm of a match on it, a Result.value default, a Result.fold error function, the then-branch of an if on Result.is_error (the else-branch on Result.is_ok), or an Option.value default over Result.to_option contains a Deploy.Prod, a call typed (Deploy.settings Deploy.prod) such as Deploy.prod-settings, or a let-, match- or val-bound name of one, up to 3 hops (Deploy.no-prod and the arguments of Deploy.host, port, database, user and password-env do not count): an unset or mistyped NL_DEPLOY then runs against production. Fail instead. Default on; not suppressible (the fallback is the hazard)." );
    ( "lint/env-name-literal", Lint, Warning,
      "The name argument of Eio.Stdenv.getenv? is not a string literal at the call (a computed name, a let-bound name, or a bare reference to the val): the settings a program reads are then not visible in its text. Write the name as a literal; secrets keep Secret.of-env?. The literal names NL_DEPLOY and NL_TEST_CHILD are refused too: Deploy reads them (Deploy.select and the test mark). Default on; not suppressible (the computed name is the hazard)." );
    ( "lint/ui-wildcard-action", Lint, Warning,
      "A `_` arm in update over an action type makes every action added later a silent no-op; list the constructors. Suppress with (lint-allow ui-wildcard-action \"reason\")." );
    ( "lint/unkeyed-response", Lint, Warning,
      "A request keyed by () cannot be told from a later one, so a stale response is applied to the world. Suppress with (lint-allow unkeyed-response \"reason\")." );
    ( "lint/duration-compare", Lint, Warning,
      "A Duration.to-ms or Duration.to-seconds result compared with =, <>, <, <=, > or >=: the int wraps under melange beyond 2^31 of the unit; compare with Duration.shorter? or Instant.within? (03 §4.9). Suppress with (lint-allow duration-compare \"reason\")." );
    ( "lint/unkeyed-write", Lint, Warning,
      "A Post, Put, Patch or Delete through Ui.load or Ui.fetch with no Idempotency-Key header: a retry after a lost response repeats the write (03 §4.11). Suppress with (lint-allow unkeyed-write \"reason\")." );
    ( "lint/ui-impure-update", Lint, Warning,
      "update, view and subs must not read or write module state, capture a capability or a mutable, or do ambient IO; it is invisible to the runtime and to replay. Suppress with (lint-allow ui-impure-update \"reason\")." );
    ( "lint/ui-update-root", Lint, Warning,
      "A Ui.make argument that is a local, a parameter or a partial passed a local function hides its body from lint/ui-wildcard-action and lint/ui-impure-update; bind it at top level or pass a lambda. Suppress with (lint-allow ui-update-root \"reason\")." );
    ( "lint/unbounded-global-table", Lint, Warning,
      "A top-level or module-level val holds a Hashtbl, a Buffer or a ref to a list, through mutex, atomic, ref, tuples, records or aliases, with no bound: it grows with the input. Use Bounded.Cache or Bounded.Queue. Default on; suppress with (lint-allow unbounded-global-table \"why it is bounded\")." );
    ( "lint/unbounded-read", Lint, Warning,
      "A call passes Int.max_int as ~max, ~max_size, ~limit or ~cap: the read has no bound. Pass a real one. Default on; suppress with (lint-allow unbounded-read \"reason\") on the enclosing fn or val." );
    ( "lint/request-keyed-table", Lint, Warning,
      "Hashtbl.replace with a key of type Req.text (directly, in a tuple or in a record field) grows with the client's requests. Use Bounded.Cache or gate the key with Req.one-of?. Default on; suppress with (lint-allow request-keyed-table \"reason\")." );
    ( "lint/nested-lock", Lint, Warning,
      "A lock body (the function a Mutex.with_lock or Mutex.swap_lock runs, and the same-file functions it calls) takes another lock: nested locks have no declared order, so two callers can deadlock. Take one lock. Default on; suppress with (lint-allow nested-lock \"order\") on the enclosing fn or val." );
    ( "lint/split-critical-section", Lint, Warning,
      "Two lock sections on one mutex in one function, where the first section's result (a binder of it, or a match or if on it) decides the second: another caller can interleave between them. Do the read and the write in one Mutex.swap_lock. Default on; suppress with (lint-allow split-critical-section \"reason\")." );
    ( "lint/consume-once", Lint, Warning,
      "A value of a phantom typestate type that is not once is passed to a transition (a same-file fn or user .nli val that takes the type in one state and returns it in another or the same state) and used again on some path, so the old handle outlives the move. Declare the type once to make reuse an error, or add (borrow p) to the callee's parameter when it does not consume (with (audit \"…\") on a user .nli val). Default on; suppress with (lint-allow consume-once \"reason\") on the enclosing fn or val or on the type." );
    ( "lint/unused-allow", Lint, Warning,
      "A (lint-allow NAME \"reason\") whose lint did not fire at that declaration during the check suppresses nothing, so its reason is stale text; remove the allow. Default on; not suppressible. Not reported on a file that does not type." );
    ( "lint/flight-reentrant", Lint, Warning,
      "The compute lambda passed to Eio.Flight.get calls Eio.Flight.get on the same flight: for the same key the leader would wait for its own promise. Compute the inner value first, or use another flight. The lint sees the flight, not the key. Default on; suppress with (lint-allow flight-reentrant \"reason\")." );
    ( "lint/quota-per-call", Lint, Warning,
      "A Quota.make call written as the ~quota argument of a call, or as the quota argument of Https.with-quota inside a fn or lambda body (a module-level val is the idiom): the quota is created per call, so it bounds one call and never the run. Make it once, in main or a module-level let, and pass it. Default on; suppress with (lint-allow quota-per-call \"reason\")." );
    ( "lint/float-clock", Lint, Warning,
      "A call of Eio.Time.now, Eio.Time.sleep, Eio.Path.mtime? or Eio.Path.mtime reads or takes the time as float seconds, which carries no unit and rounds; Eio.Clock.now gives an Instant.t, Eio.Mono.now an elapsed-time stamp, Eio.Clock.sleep takes a Duration.t and Eio.Path.modified? and Eio.Path.modified give an Instant.t. Only under --strict; tests exempt; suppress with (lint-allow float-clock \"reason\")." );
    ( "lint/shell-argv", Lint, Warning,
      "An argv list (a list literal or :: chain) in which a non-literal element follows \"-c\" (or \"-C\", \"/c\", \"-e\" after a shell or interpreter such as sh, bash, cmd, ruby, perl, node) hands data to a shell that parses it: one quote in it runs a command. Pass the command as its own argv list without a shell, or build it from literals. Default on; tests exempt; suppress with (lint-allow shell-argv \"reason\")." );
    ( "lint/secret-literal", Lint, Warning,
      "A string literal shaped like a credential (sk_live_, AKIA..., ghp_, xoxb-, -----BEGIN, password=..., and other token prefixes), or Secret.of-string applied to any literal, puts a secret in source, where every reader and every copy of the repository has it. Read it with Secret.of-env? at startup. Default on, tests included; suppress with (lint-allow secret-literal \"reason\")." );
    ( "lint/default-on-parse-failure", Lint, Warning,
      "Option.value, Result.value or Option.fold applied directly to a parse (Int.of-string?, Float.of-string?, Req.to-int?, Req.to-bool?, Secret.of-env?, Decimal.parse-*?, a T-of-yojson/of-sexp/of-req-json decoder) with a literal default turns malformed input into a plausible value, so a bad setting or request fails open. Propagate the None/Error or match it explicitly. A match whose None/Error arm yields a literal is reported only under --strict. Default on; suppress with (lint-allow default-on-parse-failure \"reason\")." );
    ( "lint/catch-discarded-at-init", Lint, Warning,
      "A top-level val whose body defaults a (catch)-kinded .nli call (Option.value, Result.value, Option.fold, or a match whose None/Error arm is a literal) hides a failure at module load: the program starts with a made-up value. Decide at startup. Default on; suppress with (lint-allow catch-discarded-at-init \"reason\")." );
    ( "lint/silent-drop", Lint, Warning,
      "A lambda passed to List.filter_map that matches a parse or decoder result and returns None for the failure arm makes undecodable elements vanish from the list; the caller cannot tell a short input from a broken one. Collect the errors or fail the batch. A named function passed to filter-map is not seen. Default on; suppress with (lint-allow silent-drop \"reason\")." );
    ( "lint/vacuous-guard", Lint, Warning,
      "String.ends-with?, String.starts-with?, Req.ends-with? or Req.starts-with? against the empty string is always true, so the guard guards nothing. Default on; suppress with (lint-allow vacuous-guard \"reason\")." );
    ( "lint/variant-eq", Lint, Warning,
      "Prelude = or <> with one operand a constructor of a variant with three or more constructors is a guard that names one case and silently lumps the rest together (and is false for a payload constructor with a different payload); a match names the other constructors. Default on; suppress with (lint-allow variant-eq \"reason\")." );
    ( "lint/float-eq", Lint, Warning,
      "Prelude = or <> (or Float.equal) with a float operand is false after arithmetic (0.1 + 0.2 is not 0.3); compare within a scale or use Decimal. Only under --strict; tests exempt; suppress with (lint-allow float-eq \"reason\")." );
    ( "lint/epsilon-compare", Lint, Warning,
      "A float compared (<, <=, >, >=) against a literal after Float.abs (-. a b) is an epsilon test; Decimal scales make the comparison exact. Only under --strict; tests exempt; suppress with (lint-allow epsilon-compare \"reason\")." );
    ( "lint/wildcard-sum-arm", Lint, Warning,
      "A match over a variant with three or more constructors that has a _ (or bare variable) arm besides other arms silently absorbs a constructor added later; list the constructors. option, result, bool and list are not looked at. Only under --strict; tests exempt; suppress with (lint-allow wildcard-sum-arm \"reason\")." );
    ( "lint/sentinel-zero", Lint, Warning,
      "Prelude = or <> between a value named id, *_id or *Id and the literal 0 treats 0 as 'no id'; use an option. Only under --strict; tests exempt; suppress with (lint-allow sentinel-zero \"reason\")." );
    ( "lint/unused-field", Lint, Warning,
      "A field of a record declared in this file with a (derive yojson), (derive sexp) or of-req-json clause that no function or val of the file reads (by field access, record pattern or update) is decoded from untrusted input and then ignored. Only under --strict; suppress with (lint-allow unused-field \"reason\") on the type." );
    ( "total/todo", Total, Warning,
      "A (todo ...) type-checks at any type but aborts at runtime; it is a stub that must be replaced before the program is finished." );
    ( "type/reserved-binder", Type, Error,
      "An (ensures ...) predicate refers to the return value as result, so no parameter of that fn may use the name; it would silently be shadowed." );
    ( "refine/bad-measure", Refine, Error,
      "A measure must be total and terminating by construction (06 §3): a body that is a single match on its first parameter (a variant, record or list), recursion only on the arm's own pattern variables, and a result sort of int, bool or a declared type." );
    ( "refine/bad-pred", Refine, Error,
      "A refinement predicate must stay in the decidable logic (06 §2.3): measures, inline preds, linear int arithmetic and immutable fields of in-scope binders; no program calls, floats, quantifiers or lambdas." );
    ( "refine/solver-missing", Refine, Error,
      "z3 was not found on PATH; install Z3 4.13.3 or pass --no-refine" );
    ( "refine/solver-version", Refine, Warning,
      "The z3 on PATH is not the pinned version 4.13.3; verdicts, budgets and the proof cache are only reproducible with the pinned solver." );
    ( "refine/precondition", Refine, Error,
      "A call must establish what the callee requires (06 §6): each refined argument, the requires contract, a nonzero divisor for / and mod, the bounds of Array.get!; the checker sees only the callee's signature." );
    ( "refine/postcondition", Refine, Error,
      "Every value a function returns must satisfy its declared result refinement and ensures contract (06 §4.2); callers rely on exactly that." );
    ( "refine/violated", Refine, Error,
      "A refined constructor argument, record field, mutable cell or assert must hold where the value is built or written (06 §6, §7.6); it is assumed wherever the value is read." );
    ( "refine/unreachable", Refine, Error,
      "An (unreachable) has precondition false (06 §5): the hypotheses on the path to it must be contradictory, or the arm must be handled." );
    ( "refine/decreases", Refine, Error,
      "A (decreases e) measure must be non-negative and strictly smaller at every recursive call (04 §2, 06 §6), so the recursion terminates." );
    ( "refine/timeout", Refine, Error,
      "The solver exhausted the obligation's deterministic resource budget (06 §9); a timeout is never success. Split the proof with an assert or raise (budget n)." );
    ( "refine/unproven", Refine, Error,
      "The solver answered unknown without exhausting its budget (06 §9); the obligation is neither proved nor refuted." );
    ( "refine/unsupported", Refine, Error,
      "A signature invariant (06 §7.5) is proved wherever the module produces a value of its type; a sig val that holds the type where no proof reaches (under an arrow, an alias, a non-covariant parameter, a polymorphic instance) is rejected, never silently assumed. The same code rejects a refined GADT constructor argument or dependent arrow whose type mentions the constructor's type variables (06 §7.2): v0 refines closed argument types only." );
    ( "refine/runtime-check-skipped", Refine, Warning,
      "Under --runtime-checks a predicate over an abstract measure has no executable form and is not checked at run time (06 §8)." );
    ( "refine/assume-denied", Refine, Error,
      "assume is denied by --deny-assume" );
    ( "refine/lemma-in-value", Refine, Error,
      "A lemma (06 §5) is a proof, erased from the program: it may be called only as a statement, a non-last element of a do (inside a lemma body, any unit-typed position), never used as a value." );
    ( "refine/lemma-arg", Refine, Error,
      "A lemma call is erased, so its arguments must be atoms (a binder, a literal or a chain of immutable field reads) whose removal changes nothing; bind any other expression with let first." );
    ( "once/reused", Once, Error,
      "A once value is used at most once on every control path (passing it, returning it, storing it, matching on it or reading a field of it uses it); a second use would act on a handle that was already handed back or transitioned." );
    ( "once/captured", Once, Error,
      "A closure (a lambda or a local letrec) can run any number of times, so it may not mention a once value bound outside it; pass the value as an argument instead." );
    ( "once/partial", Once, Error,
      "A partial application is a closure that can run any number of times, so it may not hold a once argument, nor read one through a borrowed parameter; apply every argument at once." );
    ( "once/guard", Once, Error,
      "A match guard runs before its arm is chosen and may run although another arm is taken, so it may only read once values (borrowed calls, field reads), never consume one. The same holds for a specification term (requires, ensures, assert, assume, a measure or predicate body): it is walked as a borrow context and may not consume a once value." );
    ( "once/as-duplicate", Once, Error,
      "An as pattern whose sub-pattern binds a once value would bind that value twice (the whole and the part); bind only one of them." );
    ( "once/compared", Once, Error,
      "= and compare read their operands freely and are polymorphic, so they cannot take a once value; write a borrowed observer (a fn with (borrow ..)) instead." );
    ( "once/toplevel", Once, Error,
      "A top-level val is shared by every use of its name, so it cannot hold a once value; produce the value from a fn call instead." );
    ( "once/borrow-escape", Once, Error,
      "A borrowed parameter is not consumed by the call, so the fn body may only read it: pass it to another borrowed parameter, read a field that is not once, match on it without binding once parts, or mention it in a specification term." );
    ( "once/polymorphic", Once, Error,
      "A polymorphic fn or val may duplicate or drop a value of a type variable, so a once type may instantiate only the variables its (affine ..) attribute lists." );
    ( "once/dropped", Once, Warning,
      "A once value (a payment token, a pooled handle) should be consumed on every path of its scope; one path drops it without saying so. Consume it, or bind it to _ to drop it explicitly. Paths ending in todo or unreachable are not counted." );
    ( "sql/non-literal", Sql, Error,
      "Sql.read-query and Sql.write-query read their text at compile time to check its placeholders against the parameter record and its mode; the text must be a string literal at the call (a let-bound literal, a concatenation or a parameter is not one)." );
    ( "route/non-literal", Route, Error,
      "Route.make reads its pattern at compile time to check its parameters against the params record and the method; the pattern must be a string literal at the call (a let-bound literal or a parameter is not one), and Route.make is applied to all its arguments." );
    ( "route/bad-pattern", Route, Error,
      "A route pattern starts with /, has no empty segment, and each segment is a literal of a-z A-Z 0-9 - . _ ~ (never . or ..) or :name, a parameter named a-z 0-9 - that appears once." );
    ( "route/param-mismatch", Route, Error,
      "Every :name of a route pattern is a field of its params record P (by the field's nl name, not its key): the path segment decodes into that field." );
    ( "route/param-type", Route, Error,
      "A path segment is one int, bool, Req.text, Date.t or nullary-variant value, and so is every field of a Get, Head or Delete route (a list field collects a repeated query key); any other field type is a body-only JSON field, allowed only off the path on Post, Put and Patch." );
    ( "regex/non-literal", Regex, Error,
      "Regex.of-text and Regex.of-text-with compile their pattern when the file is checked, so a pattern that does not parse is a diagnostic, never a run-time failure; the pattern must be a string literal at the call (a let-bound literal, a concatenation or a parameter is not one), and Regex.of-text is never passed as a value, a parameter default included. A pattern built from data uses Regex.lit, seq, alt, anything and group. A user .nli may not shim Nl_rt_regex, Re or another OCaml regex library, and a .nli val that builds a Regex.t from text or from a file opaque type needs (audit \"..\")." );
    ( "regex/bad-pattern", Regex, Error,
      "A pattern literal is Perl syntax as re reads it: no back-references, octal escapes or \\x{..} escapes (write a byte as \\xHH), no lookaround, inline flags or (?# comments, never empty, and no non-ASCII byte inside [..] or before a quantifier, since matching is over bytes; [\\W] is refused because re reads it as [\\w]." );
    ( "https/non-literal-origin", Https, Error,
      "Https.origin parses its origin when the file is checked, so an origin that names a path, a userinfo, a plain http scheme or an IP literal is a diagnostic, never a request to an unchecked host; the argument must be a string literal at the call (a let-bound literal, a concatenation or a parameter is not one), and Https.origin is never passed as a value, a parameter default included. A host from configuration goes through Https.origin-of-config?, a counted provenance escape that returns an option. A user .nli may not shim the TLS libraries and client paths that send/forbidden-import lists." );
    ( "https/bad-origin", Https, Error,
      "An origin literal is https://host or https://host:port: the scheme https only, matched case-insensitively, a host of LDH labels (1..63 bytes each, no leading or trailing hyphen, at most 253 bytes, no trailing dot), a port of 1 to 5 digits, 1..65535 (default 443); no userinfo, path, query or fragment, and no IP literal: a last label that holds no letter or starts with 0x is refused, since the resolver may read it as IPv4." );
    ( "https/non-literal-header", Https, Error,
      "Https.with-header and Https.with-secret-header take the header name as a string literal at the call, so the check sees every name the client may send; the value varies, the name does not, and neither builder is passed as a value." );
    ( "https/bad-header", Https, Error,
      "A header name is an HTTP token (RFC 9110): one or more letters, digits or !#$%&'*+-.^_`|~; names are compared lowercased." );
    ( "https/owned-header", Https, Error,
      "The client writes host, content-length, transfer-encoding, connection and accept-encoding itself, so no builder sets them; authorization, proxy-authorization and cookie carry credentials and are set only through Https.with-secret-header or Https.with-bearer, whose Secret.t value never reaches Test.header-names or an error string; content-type and user-agent are not secret and are set only through Https.with-header (the client writes each once), so Https.with-secret-header refuses them too." );
    ( "sql/params-not-record", Sql, Error,
      "A query's parameters are bound by name: the params function must take a record type of the file or of an imported .nli (its fields, or their (key \"..\"), are the placeholders), or unit (Sql.no-params)." );
    ( "sql/param-missing", Sql, Error,
      "Every @name placeholder of a query text is bound from the field of the parameter record whose wire name (the field name, or its (key \"..\")) is name; a placeholder with no such field has no value." );
    ( "sql/param-unreferenced", Sql, Error,
      "Every field of a query's parameter record is a placeholder of its text; a field the query never reads is a bug (a forgotten filter, a misspelt placeholder). Remove the field or use it." );
    ( "sql/param-case", Sql, Error,
      "An Mssql query's names are matched case-exactly at run time: the text's @name placeholders are numbered by exact spelling, and each is looked up by exact name in the params encoder's list and in the sqltype list. So two placeholders of one text, two keys of its params record, or two names of its sqltype list that are equal ignoring ASCII case are refused, and a placeholder spells its record key and its sqltype name exactly." );
    ( "sql/mode-mismatch", Sql, Error,
      "A read query runs on any connection, a read-only one or a pooled one included, so its text must be a read: select, values, table or show (with no insert, update, delete or merge inside and no select ... into), explain without analyze, or a with whose main statement is one of these. Transaction control (begin, commit), session state (set, reset, discard), notify, prepare and the write statements are not reads; build a write with Sql.write-query and run it with Sql.exec." );
    ( "sql/no-count", Sql, Error,
      "Sql.exec-count returns the rows a statement changed, read from the server's command tag; only a bare insert, update, delete or merge (after an optional leading with list) with no returning has a tag that ends in a count. Any other statement (a select, a returning write, create, call) has none: run it with Sql.exec, or drop the returning." );
    ( "sql/bad-placeholder", Sql, Error,
      "nl binds parameters by name: a query text writes @name and the compiler numbers them; a $1-style positional placeholder would bind by an order nothing checks. An @name written right after an operator character (a <@b, tsv @@q) is read as the operator's end and a placeholder, which changes the operator: put a space between them." );
    ( "sql/empty-text", Sql, Error,
      "A query text that is empty or only whitespace is no statement; the server would reject it at run time." );
    ( "sql/unsupported-type", Sql, Error,
      "nl sql-gen maps each Postgres type it knows (int, bool, text-like, float, numeric by scale, timestamptz, date, json, bytea) and each SQL Server type it knows to an nl type; a column or parameter of any other type (an array, an enum, a range; varbinary, xml, sql_variant, a table type) has none, so its query is left out of the output. Cast it in SQL. An Mssql constructor also refuses a parameter whose declared type is Sql.Unsupported (a field type with no SQL Server parameter type)." );
    ( "sql/unsupported-feature", Sql, Error,
      "An MSSQL query text (Mssql.read-query, write-query, batch-query) may not hold DDL (create, alter, drop, truncate, grant, revoke, deny, select ... into: migrations are `nl-sql migrate` (11 §6)), a #temp table (session state a pooled connection does not keep, and describe cannot read it), a GO separator (a client convention, not T-SQL), set nocount (it hides the row counts nl reads), set implicit_transactions or set ansi_defaults (it turns implicit transactions on; later writes stay uncommitted on a pooled connection), each also inside a set option list or transaction control (begin tran, save tran, commit, rollback: use Mssql.transaction)." );
    ( "sql/unauthed-query", Sql, Error,
      "nl sql-gen --authed DIR=@NAME: every query under DIR must contain the placeholder @NAME (the principal filter, such as @session.role); a query without it would run for anyone, so nothing is written." );
    ( "sql/name-clash", Sql, Error,
      "nl sql-gen writes one module per query, named from its file, with field and constructor names unique per module; two files with one module name, two columns or parameters with one field name, or two constraints with one constructor would overwrite each other, so nothing is written." );
    ( "sql/describe-failed", Sql, Error,
      "nl-sql describe prepares each query on the server to learn its parameter and column types; the server refused this one (a syntax error, an unknown table or column), or its text is neither a read nor a write statement, so it is left out of the describe document. nl sql-gen reports it too when a document's mode or parameter names disagree with the query text (a hand-edited or stale document)." );
    ( "sql/authed-unmatched", Sql, Error,
      "nl sql-gen --authed DIR=@NAME guards the queries whose file lies under DIR (relative to --root); a DIR that holds no query of the describe document guards nothing, which is usually a misspelt directory or a wrong --root, so nothing is written (it fails closed)." );
    ( "sql/migration-name", Sql, Error,
      "nl-sql migrate orders migrations by their file names: NNN-name.sql, three to eighteen digits, a dash, then a lowercase letter or digit, then lowercase letters, digits and dashes; the migration's name is the file name without .sql. Any other name has no place in the order." );
    ( "sql/migration-encoding", Sql, Error,
      "A migration file is sent to the server as UTF-8 text (one leading byte-order mark is stripped); a file that is not UTF-8 (often UTF-16 from an editor) would be sent garbled. Save it as UTF-8." );
    ( "sql/migration-order", Sql, Error,
      "Migrations run in the order of their numbers, each once: two files with one number, a number with no file between the lowest and the highest, or a pending file numbered below one already applied (a merged branch) would run in an order no one wrote. Renumber the file." );
    ( "sql/migration-batch", Sql, Error,
      "An MSSQL migration is split into batches at GO lines; GO n (repeat the batch n times) is a client convention nl-sql migrate does not run. Write the statement n times or a loop." );
    ( "sql/migration-mix", Sql, Error,
      "SQL Server compiles a whole batch before it runs any of it, so a batch that alters a table and then updates the new column fails to compile (Invalid column name), and a create procedure, function, trigger or view must be alone and first in its batch. Put GO between the DDL and the DML. Postgres files are one transaction and may mix them." );
    ( "sql/migration-nontx", Sql, Error,
      "nl-sql migrate runs each file inside one transaction; some statements cannot run inside a transaction block (create index concurrently, vacuum, create database, alter system, copy from stdin; on SQL Server create database, backup, restore, reconfigure, fulltext statements). Apply them by hand, outside the migration files. Statements whose effect outlives the file's transaction are refused too: SQL Server use (it switches the database, so the journal row would be written elsewhere) and Postgres set search_path, set role and set session authorization without local (write set local)." );
    ( "sql/migration-tx", Sql, Error,
      "nl-sql migrate wraps each file in one transaction and records it in the same transaction; a file's own begin, commit or rollback (or SQL Server set implicit_transactions or set ansi_defaults, on or off, which change how the runner's transaction nests) would end that transaction early, so a failure later in the file leaves the earlier part applied and unrecorded. Remove the transaction control." );
    ( "sql/migration-lex", Sql, Error,
      "A migration file that ends inside a string literal, a quoted name, a dollar quote or a block comment would send everything after the opening quote as one token, hiding the statements (and, on SQL Server, the GO lines) in it. Close the string or comment." );
    ( "sql/migration-empty", Sql, Error,
      "A migration file or an MSSQL batch that holds only whitespace and comments sends no statement; Postgres answers it with an empty-query reply that the driver does not finish reading. Remove the empty file or batch, or put a statement in it." );
    ( "sql/migration-changed", Sql, Error,
      "A migration's sha256 is recorded when it is applied; a file that changed since (a line-ending change included) no longer describes the database, and editing it changes nothing already applied. Restore the file and write a new migration." );
    ( "sql/migration-missing", Sql, Error,
      "The journal records a migration whose file was not given; applying the rest without it would hide a schema step no file explains. Pass every migration file." );
    ( "sql/migration-env", Sql, Error,
      "The journal records the --env of each migration; a run against the same database with another --env is refused, so a mislabelled production run cannot skip the approval. Under the nl test marker only --env test runs." );
    ( "sql/migration-approval", Sql, Error,
      "A production migration needs a recorded approval: --approval-env VAR names a variable whose non-empty value is the approval; the journal records the variable name and the sha256 of the value, never the value. The approval variable must not be the --password-env variable." );
    ( "sql/migration-failed", Sql, Error,
      "A statement of the migration, or a journal read or write, failed on the server (on SQL Server the journal insert also fails when a file left the configured database or the runner's single transaction level); the file's transaction was rolled back, nothing after it ran, and nothing was recorded for it; the files before it stay applied and recorded. The message names the file, the step and the server's message." );
    ( "sql/migration-backfill", Sql, Warning,
      "Many updates keyed by literal values of one table in one migration are a data snapshot: they encode rows as they were when the file was written, and are wrong on any database that differs. Backfill from a query over the data instead." );
    ( "sql/migration-enum-value", Sql, Warning,
      "Postgres runs alter type ... add value inside a transaction, but the new value cannot be used in that same transaction; use it from the next migration file." );
    ( "ui/tag-name", Ui, Error,
      "A view names elements by string literal from a fixed list, so no program can create a script, iframe, object, embed, base, link or meta element from data." );
    ( "ui/attr-name", Ui, Error,
      "Plain-string attributes come from a fixed list that excludes URL-, script- and style-bearing names; those have typed constructors (Ui.href, Ui.src, Ui.on-…) or are out of scope." );
    ( "sql/naive-timestamp", Sql, Warning,
      "A timestamp without time zone is a wall-clock reading with no zone: it is typed string, not Instant.t. Store timestamptz, or cast in SQL (at time zone 'UTC')." );
    ( "sql/numeric-scale", Sql, Warning,
      "nl sql-gen types numeric by its scale: 2 is Decimal.cents, 4 Decimal.bp, 6 Decimal.micros; any other scale (or none) is typed string. Declare the column numeric(p,2|4|6) or cast in SQL." );
    ( "sql/float-column", Sql, Warning,
      "A float column or parameter named like money (price, total, amount, ...) loses cents to binary rounding (lint/float-money, which does not read generated .nli files). Use numeric(p,2) (Decimal.cents) or cast in SQL." );
    ( "sql/policy-shape", Sql, Error,
      "A (sql-policy NAME clause+) item of a .nli file starts (dialect mssql) (schema \"FILE\") and continues with the clauses of the vocabulary page, each at most once except tenant, owned, same-tenant, link, global-read, procedure and writes; SQL names and placeholders are string literals, a staff or principal TYPE names a type of the importing program. transitions, invariant and (dialect pg) are not supported." );
    ( "sql/policy-duplicate", Sql, Error,
      "A program is checked against one SQL policy per dialect: two imported (sql-policy ..) items of one dialect would leave it unclear which database a query runs on. Import one, or merge their clauses." );
    ( "sql/unchecked-reason", Sql, Error,
      "(sql-unchecked KIND \"reason\") exempts one query from the SQL policy and is counted in trust.sql_unchecked and listed by nl audit --sql. KIND is access or shape; it goes on a top-level val bound to an Sql or Mssql query constructor, before the body." );
    ( "sql/policy-access", Sql, Error,
      "A query of a file importing an SQL policy may read or write a row of another principal: z3 found values (shown, named by SQL source) under which the text's conditions hold and the row's owner is no principal the text's sign-in proves. Add the owner conjunct, a guard, or (sql-unchecked access \"reason\"). Except a write to a login match column (the login and staff clauses' match columns): no escape admits it and the builder refuses it; the one route is a bodyless trusted (procedure ..) contract in the policy, counted in trust.sql_unchecked." );
    ( "sql/policy-unproved", Sql, Error,
      "An access obligation of an SQL policy could not be decided: the solver gave up, ran out of budget, or the text runs an exec without a procedure contract, an exec of a procedure name of more than dbo. and one part, or dynamic SQL. Simplify the text, declare the procedure, or escape the val with (sql-unchecked access \"reason\"). The escape does not admit sp_executesql, an exec with no contract or an exec of a multi-part procedure name." );
    ( "sql/policy-unparsed", Sql, Error,
      "A statement of a policy-covered query is outside the checked subset (select, insert/update/delete without output into, declare, set @v, if/else, begin/end, throw, return, exec): goto, try/catch, while, any set option, transaction control, dynamic SQL, merge, cursors, unparsed text; or a name that is not 1-part or dbo. in the schema snapshot, or a write to a table with a trigger. The whole batch is unproved. Rewrite it in the subset, or escape the val with (sql-unchecked access \"reason\"). A literal already under (sql-unchecked access ..) gets this code, its message ending \"refused under the access escape\", only for what the escape does not waive (an unknown table or column, a name of more than dbo. and one part, a user function, merge or unparsed text, the text rules, a login match column carried out, compared with a column or written by a set, an insert column list or an output .. into, a star argument over the login table, sp_executesql or an exec with no contract, and any of these in the body of a contracted procedure the text runs): the escape cannot help, so fix the text." );
    ( "sql/policy-contract", Sql, Error,
      "A procedure body checked against its (procedure ..) contract does more than the contract says: it creates another procedure, has other formals, assigns an output the contract does not list, or reads or writes a table outside (reads ..) and (writes ..), or runs a statement that may write any table. Declare the effect in the contract, or change the body." );
    ( "sql/policy-ambiguous", Sql, Error,
      "An unqualified column is a column of two sources of one query block, by the schema snapshot; the server refuses it too. Qualify it with its alias." );
    ( "sql/policy-unbounded-write", Sql, Error,
      "An update or delete of a query under an SQL policy has no where, and no inner join on, with a conjunct that names a column of its target row and is no comparison of an expression with itself (an or needs every disjunct to), so it may write every row of its table, a tenant table or not (on a staff path the access proof alone admits it). A syntactic backstop, not a proof. Add the where that names the rows, or escape the val with (sql-unchecked shape \"reason\")." );
    ( "sql/policy-write-set", Sql, Error,
      "A query's computed write set (each table, operation and column its text writes; a contracted exec writes its contract's tables, any other exec any table; an output into writes its table) is not within the (writes NAME (TABLE COLUMN+)+) clause of the val or fn holding the literal, or (writes-declared all) requires a clause it lacks, or it writes a table that is no table of the schema snapshot. Declare the write, or change the query." );
    ( "sql/policy-principal-type", Sql, Error,
      "A staff or principal placeholder of an SQL policy must be a params field of the declared TYPE (sig-abstract, minted only by a checking function), so that a request value is never taken for a principal. Give the field that type." );
    ( "sql/build-policy", Sql, Error,
      "A (sql-queries Import.policy ..) form builds its queries from one policy item and its schema snapshot: the item must load, the form must have (principal Who) exactly when the policy has a login, staff or principal clause, and no policy placeholder may be one the builder declares (@principal, @target, @k<N>). Fail closed: no query is built otherwise." );
    ( "sql/build-duplicate", Sql, Error,
      "A query name, an alias of one query, a step name or a row item is defined once, so every generated module, placeholder and field has one meaning." );
    ( "sql/build-shape", Sql, Error,
      "A built query is written in the closed grammar of sql-queries: names exact as the snapshot spells them, aliases in scope, joins along one-column foreign keys, steps that read no table an earlier step wrote, guards of if_safe forms only, parameter names that map to distinct, unreserved placeholders. like, paging and anything else outside the supported subset is hand text." );
    ( "sql/build-shadowed", Sql, Error,
      "The items a (sql-queries ..) form expands to name prelude modules, values, constructors and types (Mssql, Sql, Outcome, List, +, Some, int ..) by their plain spelling, and nl has no spelling an (open ..) or a definition of the file cannot re-bind; a form at whose position one of them resolves to anything but the prelude's is refused. Move the (open ..) or the definition below the form, or rename it." );
    ( "sql/build-type", Sql, Error,
      "Every value of a built query meets a column and takes its type from the snapshot: a parameter meets one column type, a comparison joins one type family, a constant is printable ASCII text or a non-negative integer in the range of its column, (now) meets a date/time column. Decimal and date/time parameters and binary row items are not supported." );
    ( "sql/build-table", Sql, Error,
      "A built query names only tables its policy classifies (tenant, owned, global, global-read); a global-read table is read, in its listed columns only, in select, count and exists, and never written; the login table is written only as the caller's own row. Classify the table, or write the query as hand text." );
    ( "sql/build-write", Sql, Error,
      "A built write never sets an owner, via or login column (the builder fills or checks them), lists every NOT NULL column of an insert, writes a foreign key into a tenant or owned table only from a parameter, a text constant, null, the parent's key column, a new id of a parent row or (login-id) of the login key, and bounds an update or delete by a where naming a target column (the login table's own row excepted)." );
    ( "sql/schema-drift", Sql, Error,
      "The committed schema snapshot a policy reads ((schema FILE)) no longer matches the database nl-sql schema reads it from: regenerate it with nl-sql schema and review the difference. Only a run that reads the database can report it; nl check reads the committed file and never connects." );
    ( "sql/status-write", Sql, Warning,
      "The generator twin of lint/sql-status-write (which does not read generated .nli files): a described update sets a status column its where clause does not mention outside a subquery. Add the expected state to the where clause and treat a count of 0 as stale." );
    ( "sql/money-column", Sql, Warning,
      "An MSSQL money or smallmoney column or parameter has a 4-digit scale the server rounds in, and no nl type of its own: nl sql-gen types it string. Cast it to decimal(19,2) in SQL to get Decimal.cents." );
    ( "sql/outer-join-nullability", Sql, Warning,
      "The catalog says a column is NOT NULL, but a left, right or full outer join can return NULL for it; nl-sql describe types such a column option (only the first relation of a left join keeps its flag), so a NOT NULL column read through an outer join is (option T). Coalesce in SQL to keep a plain type." );
    ( "send/unsendable-capture", Send, Error,
      "A parallel branch runs on another domain, so everything it captures must be sendable; (ref a) is always local." );
    ( "send/local-arrow", Send, Error,
      "A function value of mode local (a named function, a parameter or a partial application) may mention a value that is not sendable, so it cannot be passed where (sendable (-> ...)) is required. The message prints the chain of free variables that made it local." );
    ( "send/not-sendable-type", Send, Error,
      "A type required sendable (a (sendable a) constraint, atomic contents, domain-local storage, a branch result or a promise) is local, so its values must not cross domains. Change the type, or declare (type t sendable) if the representation permits." );
    ( "send/lock-escape", Send, Error,
      "The result of with_lock or swap_lock leaves the critical section, so it must be sendable; otherwise guarded contents would escape the lock. Return a sendable projection or a copy." );
    ( "send/sig-grade", Send, Error,
      "The implementation of a signature item has a grade or mode that exceeds the one the signature declares; clients rely on the declaration. The message names the field, constructor or free variable." );
    ( "send/forbidden-import", Send, Error,
      "Domain, Domainslib, Thread, Eio.Domain_manager and Eio.Executor_pool bypass the sendable analysis; use Par instead. A user .nli may not shim into them (however spelled), into the runtime Nl_rt, Nl_rt_eio or Nl_rt_regex, into Atomic (use the prelude Atomic), Obj, Marshal, Parsing, input_value or a Camlinternal* module, into Re, Str, Pcre, Pcre2, Re2 or a legacy Re_* module (use Regex), or into a TLS client: Nl_rt_https, Nl_rt_tls, Tls, Tls_eio, Tls_lwt, Tls_async, Tls_mirage, X509, Ca_certs, Mirage_crypto_rng, Mirage_crypto_rng_unix, Ssl, Async_ssl, Lwt_ssl, Conduit_lwt_unix, Conduit_async, Conduit_lwt_tls, Cohttp_eio.Client, Cohttp_lwt_unix.Client, Cohttp_async.Client or Nl_rt_tds.Tds_tls (use Https), or into a raw SQL driver: the Pgx, Pgx_unix, Pgx_async, Pgx_lwt, Pgx_lwt_unix, Postgresql, Mysql and eight Caqti_* heads and Nl_rt_sql_io, or Nl_rt_sql.exec_batch, Nl_rt_mssql.exec_batch and Nl_rt_mssql.describe_rows (use Sql.read-query, Sql.write-query or the Mssql twins on a literal), or Nl_rt_sql.protected_systhread (use Par). A dotless val shim is read under its import's path." );
    ( "nli/provenance-audit", Parse, Error,
      "A user .nli item that turns Req.text or Secret.t into plain string, or mints Html.t, Url.t or Req.json-out, bypasses the provenance gates; it must carry a non-empty (audit \"reason\") so that trust.provenance counts it and nl audit --provenance lists it." );
    ( "nli/paid-shape", Parse, Error,
      "A (paid n) .nli value is charged n units of its quota before every call, so its type is (-> (~quota : Quota.t) argty* (result T string)) with the prelude's Quota.t first, a final result that carries no refinement (the quota error could not satisfy it) and n a positive literal; it is not (pure), and (catch) (an option result) and a typed catch row do not combine with it, (catch string) does." );
    ( "nli/catch-shape", Parse, Error,
      "A (catch Tag…) .nli value turns the named OCaml exceptions into the constructors of a closed error row, and nothing else: it is a function, not (pure), each spec a known tag or (Tag \"Module.Exn\") naming an exception that may be caught, its result written (result T (| Tag…)) with exactly the specs' tags and payloads, and no refinement on the whole result (the wrapper builds the Error)." );
    ( "nli/catch-callback", Parse, Error,
      "A (catch Tag…) value may take a function, but then its row may not hold Failure, Invalid_argument, Division_by_zero or Sys_error: nl-emitted code and the runtime raise them inside the callback, and the wrapper would turn them into this value's Error." );
    ( "nli/catch-target", Emit, Error,
      "A (catch Tag…) row naming an exception that exists only under OCaml (Unix, Yojson, Eio) cannot be compiled for --target melange; the use is refused whatever (target …) the item carries." );
    ( "nli/paid-conflict", Parse, Error,
      "Every declaration of one OCaml shim in a program's .nli files agrees on (paid n): a second declaration without it, or with another n, would reach the paid function uncharged or charge it differently." );
    ( "send/missing-audit", Send, Error,
      "A sendable assertion in a .nli file is a trusted claim about foreign code; it must carry a non-empty (audit \"reason\") saying why it holds. A user .nli item whose type mentions atomic, mutex, domain_local or Par.promise is such a claim too: it could build one with local contents." );
    ( "send/unsafe-reason", Send, Error,
      "unsafe_sendable is an audited escape hatch; its reason must be a non-empty string literal so that nl audit --parallel can list it." );
    ( "send/unsafe-denied", Send, Error,
      "unsafe_sendable is denied by --deny-unsafe; remove the hatch or prove the value sendable." );
    ( "send/par-in-fiber", Send, Warning,
      "A Par operation inside a function passed to an Eio.Fiber primitive or to Eio.Clock.with-timeout? blocks the fiber scheduler until the pool finishes. Move it out of the fiber." );
    ( "send/par-in-lock", Send, Error,
      "A `Par` task inside a lock body deadlocks if the task takes the same mutex; start and join tasks outside the lock." );
    ( "send/lock-not-applied", Send, Error,
      "`Mutex.with_lock` and `swap_lock` must be applied directly to the mutex and the body; an alias or partial application hides the lock section from send/par-in-lock and lint/nested-lock. Apply `Mutex.with_lock m (lambda …)` at the use site." );
    ( "send/lock-order", Send, Error,
      "A lock taken inside a lock body must have a strictly greater declared level (`Mutex.new ~level:n`); an equal or lower level is a lock-order deadlock in waiting. Give the inner lock a higher level, or take one lock." );
    ( "send/mode-mismatch", Send, Error,
      "A function value that demands a sendable argument flows to a position that cannot carry the demand, so the requirement would be lost. Annotate the parameter (sendable (-> ...)) or apply the function directly." );
    ( "total/no-decrease", Total, Error,
      "Every recursive call must pass a strict sub-term of some parameter (04 §2); add (decreases e) or mark the function (partial \"reason\")." );
    ( "total/partial-in-logic", Total, Error,
      "A (partial) function cannot appear in a requires/ensures predicate or a decreases measure: logic must be total (04 §2, 06 §2)." );
    ( "total/lemma-partial", Total, Error,
      "A lemma (06 §5) must be total: its ensures is assumed wherever it is called, which is sound only if the proof terminates. No (partial), no (todo ..), no call of a partial function." );
    ( "total/lemma-impure", Total, Error,
      "A lemma (06 §5) must be pure: it is erased, so it may not take a capability or mutable parameter, write state or perform IO." );
    ( "emit/name-collision", Emit, Error,
      "Two nl names in one scope map to the same OCaml name; the emitter does not guess which one to rename." );
    ( "test/no-printer", Test, Warning,
      "A property argument whose type has neither a derived sexp nor show printer prints as <opaque:T> in counterexamples. Derive sexp or show for the type so failures are readable." );
    ( "emit/unsupported", Emit, Error,
      "The construct has no OCaml lowering; emitting something else would silently change the program." );
    ( "emit/ocaml-error", Emit, Error,
      "The generated OCaml was rejected (by ocamlformat or the OCaml compiler); this is a bug in the nl emitter, not in the program." );
    ( "emit/module-name-reserved", Emit, Error,
      "The file's module name equals an OCaml Stdlib, runtime or library module the emitted code relies on; linked with other files it would shadow that module. Rename the file. Also a module the file defines, at any depth (a functor parameter included), whose OCaml name is `Nl_rt`, starts with `Nl_rt_` or is `Sexplib0` or `QCheck2`: emitted code naming the runtime would reach it. Rename the module." );
    ( "emit/target-unsupported", Emit, Error,
      "A program is compiled for one target. Under melange, prelude modules, vals, derivers and libraries without a faithful JavaScript runtime are refused; under ocaml, the browser root `Ui.env` and its vals are." );
    ( "emit/target-main", Emit, Error,
      "`main` is a program's root and takes the target's capability: `Eio.env` under ocaml, `Ui.env` under melange; the other type has no entry point on this target." );
    ( "emit/target-int", Emit, Error,
      "Under melange an `int` is 32 bits; a literal outside \u{2212}2^31\u{2026}2^31\u{2212}1 would wrap silently, so it is refused." );
    ( "emit/unknown-library", Emit, Error,
      "A (require ..) name must be listed in the prelude's library table (prelude/libraries.sexp) so that it maps to a findlib library." );
    ( "emit/runtime-needed", Emit, Error,
      "Module mode inlines only the Stdlib-only runtime helpers of Rt_inline and the Eio shims of Rt_inline_eio; any other runtime reference, or a library-backed prelude module used without (require ..), would make the module depend on nl_rt or a findlib library the target does not have. A type whose definition is inlined ((mutex T), Process.failure, Outcome.t) cannot appear in the signature: the .mli cannot name the inlined Guard.t, Nl_rt_eio.failure or Nl_rt.Outcome.t (Outcome.t alone is accepted under --allow-runtime, where Nl_rt is the library)." );
    ( "emit/runtime-used", Emit, Warning,
      "The module was emitted with --allow-runtime and references the nl runtime library nl_rt (the parts it cannot inline, such as Par); the target must link nl_rt." );
    ( "emit/module-main", Emit, Error,
      "A module written beside existing OCaml has no entry point; main belongs to a project emitted with --out." );
    ( "build/no-stamp", Build, Error,
      "The directory has no readable nl-build.json, so it was not written by `nl build`. Nothing in it can be vouched for." );
    ( "build/tree-modified", Build, Error,
      "A file in the served tree differs from the checksum list in its stamp, is missing, or was added after the build. Files in a served tree are written only by `nl build`." );
    ( "build/compiler-changed", Build, Error,
      "The tree was built by a different nl binary (version, prelude or executable digest), which cannot vouch for its sources. Run `nl build` again." );
    ( "build/stale-tree", Build, Error,
      "An input recorded in the stamp changed, vanished or appeared since the tree was built. Run `nl build` again." );
    ( "build/bad-argument", Build, Error,
      "An argument of `nl build` is invalid or inconsistent, such as a mount not starting and ending with `/` or a page template without exactly one head marker." );
    ( "build/not-a-tree", Build, Error,
      "The output directory exists, is not empty and does not hold an nl build stamp, so nl refuses to write into it." );
    ( "build/target-unsupported", Build, Error,
      "`nl build` writes a served tree only for melange; a native executable is `nl build --native FILE --out DIR`, which takes no --target." );
    ( "build/runtime-mismatch", Build, Error,
      "`nl build --native` links the nl_rt that findlib finds (OCAMLPATH, then the switch's lib); its runtime-id file must equal the runtime-id this nl was built with, so that the emitted code and the runtime agree. Reinstall nl_rt from the checkout nl was built from (`opam reinstall nl_rt`), or put that checkout's nl/_build/install/default/lib first on OCAMLPATH." ) ]

let lookup code =
  match List.find_opt (fun (c, _, _, _) -> String.equal c code) all with
  | Some (_, p, s, e) -> (p, s, e)
  | None -> invalid_arg ("Codes.lookup: unknown code " ^ code)

let phase_names = [ "parse"; "expand"; "type"; "once"; "sql"; "route"; "regex"; "https"; "ui"; "error"; "refine"; "send"; "total"; "test"; "emit"; "build"; "lint"; "internal" ]

let phase_of_code code = match String.index_opt code '/' with Some i -> String.sub code 0 i | None -> code

let phase_rank code =
  let pre = phase_of_code code in
  let rec go i = function [] -> List.length phase_names | x :: r -> if x = pre then i else go (i + 1) r in
  go 0 phase_names
