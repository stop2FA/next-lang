This directory holds example nl programs that the compiler's test suite compiles and runs (spec 05 §4). They also serve as the few-shot corpus shown to models writing nl. `index.tsv` lists each example's topics (`file<TAB>topics<TAB>source<TAB>license<TAB>date`, topics comma-separated); `nl examples --topic T` lists the files with topic T.

The worked examples of spec 06 §13 (refinement types), one file each, with the example's
functions (the same forms as 06's text, in `nl fmt` canonical layout rather than 06's), the definitions
they need repeated, and tests; `nl check examples/refine-*.nl` reports nothing:

| file | example |
|---|---|
| `refine-1.nl` | Example 1: safe array indexing (`sum-from`, a `decreases` measure over `alen`) |
| `refine-2.nl` | Example 2: division by the length of a non-empty list (`mean`, the `sum-of` measure) |
| `refine-3.nl` | Example 3: `head!` of a non-empty list, its `[]` arm proved `unreachable` |
| `refine-4.nl` | Example 4: sorted insert (the `first` and `sorted` measures) |
| `refine-5.nl` | Example 5: digit parsing with a length bound and evidence-carrying errors |
| `refine-6.nl` | Example 6: a connection handle with phantom states, an abstract measure and an invariant |
| `refine-7.nl` | Example 7: a money transfer that conserves the total over bounded cents |
| `refine-8.nl` | Example 8: a bakery proofing schedule (a rest within the week, the water for a hydration, an oven slot within the overproof window, the proofer's power cost) over a local refined alias and the prelude `Decimal` scaled integers |

`stats.nl` is the negative example of 06 §10: Example 2 with `(list int)` in place of
`(nelist int)`, in `nl fmt` layout. It has no `index.tsv` row, so `nl examples` does not offer it; `nl check` reports the
`refine/precondition` diagnostic of 06 §10 (pinned in `nl/tests/cram/m5-check.t`).

`par-4.nl`, `par-5.nl` and `par-6.nl` are the programs of 07 §13 E4, E5 and E6 and are refused on purpose:
`nl check` reports `send/unsendable-capture`, `send/lock-escape` and `send/unsendable-capture`, as
`nl/tests/unit/test_examples.ml` checks. They have no tests and, like `stats.nl`, no `index.tsv` row.

The limited GADTs of spec 03 §4.4, one file each, with the 03 §4.4 use case it shows. Each is
`nl check` clean with refinement on, has tests, and builds and runs (`nl/tests/e2e/gadt-examples`).

| file | 03 §4.4 use case |
|---|---|
| `gadt-interp.nl` | a typed expression evaluator: `eval : (-> (expr a) a)`, and `eval-int` with no `Bool`/`Eq` arm |
| `gadt-vec.nl` | length-indexed vectors with `z`/`s` index types: `head` of a non-empty vector, `zip` of equal lengths |
| `gadt-state.nl` | a state machine in the type: a `door` that opens, closes, locks and unlocks only in its legal states |

The typestate examples of spec 06 §11, one file each. Each handle type is `once`, so a used
handle cannot be used again (`once/reused`) and a handle left unconsumed on some path is a warning (`once/dropped`).
Each file is `nl check` clean (0 errors, 0 warnings). Three of them import a stub `.nli` of `examples/nli/` with no
OCaml behind it; `nl/tests/e2e/typestate-{charge,pool,repair}` run their bodies verbatim against scripted nl modules
and check their refused companions (`nl/tests/unit/once/examples/`).

| file | what it shows |
|---|---|
| `typestate-charge.nl` | a pending card charge confirmed or refunded on both paths of the order write; the `let?` shape that forgets the refund is `once/dropped` |
| `typestate-pool.nl` | a connection-pool bracket written in nl: the callback hands the handle back, so it cannot keep, return or reuse it |
| `typestate-repair.nl` | a bike on a repair stand `booked → quoted → waiting → ready`, or `parked` when it goes back unrepaired: a priced job within the owner's budget yields a `once` consent that one `reserve` spends; the parts hold is retried under one idempotency key while the supplier gives no answer, and an unanswered hold hands the consent back unspent; a discontinued part releases its hold; the fitted part arrives as a `once` crate from the stub; keyed stock levels with an `(Unknown string)` arm |
| `typestate-response.nl` | an HTTP response `head → body → sent` that cannot be written after it is finished |

The time examples of the time prelude, one file each. Each is `nl check` clean (0 errors, 0 warnings, the default-on `lint/float-time` and `lint/ambient-clock`
included) and imports nothing; its tests use a POSIX rule zone (`Tz.of-posix?`) and written-down instants, so they read
no tzdata and no clock, and they build and run through `nl test` (`nl/tests/unit/test_examples.ml`). The wall clock is
read only through `Eio.Clock.now`, elapsed time only through `Eio.Mono`; `nl/tests/e2e/time` runs both, loads
`America/Chicago` from tzdata and checks it against the POSIX rule.

| file | what it shows |
|---|---|
| `time-calendar.nl` | an event stored as two `Instant.t` (RFC 3339 wire form); the Google Calendar dates printed by `Datetime.to-basic`, which takes only a UTC view; an HTML `datetime-local` value written and read in the event's zone, with `Exact`/`Fold`/`Gap` matched by name |
| `time-timer.nl` | a timer whose `Start`/`Tick`/`Stop` actions carry an instant read in an effect; the pure reducer books a run across midnight with `Datetime.split-days` (23:50 to 00:20: 10 min and 20 min); elapsed time from `Eio.Mono.since`, a loop over `Clock.sleep-until` of computed deadlines |
| `time-tides.nl` | a tide table decoded through a `Tide` sig whose abstract `passage` is minted only when a gauge reading lies within 20 minutes of now (either side, `Instant.within?`) and leaves 50 cm under the keel, closing at the next predicted low water; the tidal range of the decoded waters; the next high water awaited with `Clock.sleep-until`; a harbour notice's local 01:30 on the fall-back night resolved by `Datetime.of-civil?` in a POSIX rule zone (`CST6CDT`) to its first occurrence; nights to the next spring tide by `Date.days-between` |
| `time-session.nl` | a login session and a provider token that carry `Instant.t` expiries checked against `Eio.Clock.now`; a TTL cache whose ages are `Eio.Mono.since` of an `Eio.Mono.stamp` |

The typed-SQL examples of the `Sql` prelude, one file each. Each is `nl check` clean (0 errors, 0 warnings).
`sql-hut-rollcall.nl` and `mssql-hut-desk.nl` import OCaml's own `Stdlib.Sys` (`nli/sys.nli`, for `main`'s argv), `sql-build.nl`
imports its policy, and the others import nothing. Their tests
run through `nl test` with no database: query texts, encoded parameters, rows from `Sql.row-of-list`, the conflict
decoder. With `NL_DEPLOY` unset, `main` prints the query texts; it connects only when `Deploy.select` names an
environment, with the password from that environment's variable. `nl/tests/e2e/sql-static` builds the same Postgres queries and prints them;
no case in this tree talks to a server.

| file | what it shows |
|---|---|
| `sql-hut-booking.nl` | a trail-hut booking: an offer read that joins the hut's valley and excludes closed nights with `not exists`, decoded by hand (a NULL night fee is a donation-only hut, never a zero fee); a stay insert binding a `daterange` and returning its night count, with `stays_pkey`, `stays_booking_ref_key` and the exclusion constraint `stays_room_nights_excl` decoded by `sql-conflict`; the party leader upserted with `on conflict .. do update` in the same `Sql.transaction`; deposits as `Decimal.cents`; the booking reference an `Idem.of-parts` key, so a duplicate is the stay already booked and an `Unknown` commit is retried a bounded number of times (`decreases`) |
| `sql-hut-rollcall.nl` | a warden's roll call. The `Rota` sig keeps `on-duty` abstract, and only `on-duty?` makes one, from a badge that `badge-of?` accepted for the same hut; `badge-of?` is a stand-in that splits the badge on `:` and compares its tag with the key by `Secret.equal?`, not a real login. `on-duty-to-sql` lets the value fill the params field `(warden : Rota.on-duty (key "rota.warden"))`. The roll query joins the rota to scope its rows, uses one placeholder three times and runs on a read-only connection. A request path parses to one case of the `route` type, and `answer-of` handles every case |
| `mssql-hut-desk.nl` | a hut's check-in desk over SQL Server (`Mssql.*`, the `Sql` codecs and errors): `rooms-query` a `read-query` with `[brackets]` and an `N'..'` literal holding a doubled quote, `record-arrival` a `write-query` with `output inserted.*` and three decoded key names (one a unique index), `take-bunks` a guarded update counted with `Mssql.exec-count` (0 rows is a full room, rolled back), `sweep-holds` a `batch-query` whose locals `@cutoff` and `@released` are no parameters, its rows the final select. Each query is given the column types of its params record (`check-in-sql-types` and the like), with `bool` sent as `bit` and `Date.t` as `date`. `main` opens its connection inside `Eio.Switch.run`, requires TLS and trusts either a `Ca-bundle` or a `--fingerprint`; no case in this tree runs it against a server |
| `sql-build.nl` | tenant scoping with built queries: one `(sql-queries Notes-db.notes (principal Who) ..)` form over its own policy `nli/sql-build-db.nli` and snapshot `nli/sql-build-schema.json` (a synthetic two-tenant notes app: `accounts` the login table, `notebooks` a tenant table, `notes` owned through `notebook_id`, `tags` global); six queries (a select with an inner and a left join, a count, an insert returning the new id, an update, a delete, a two-step batch) and no hand query text; it imports the policy, not `Stdlib.Sys`, and has no `main`; its tests read the built literals through `Mssql.text-of` and `param-names`, a `Row` decoder and `Counts.total` |

Three UI examples of the `Ui` prelude, one file each. Each is `nl check` clean (0 errors, 0 warnings: the default-on `lint/ui-wildcard-action`, `lint/unkeyed-response` and
`lint/ui-impure-update` included), imports nothing and never writes `(open Ui)`. A program is a value built by `Ui.make`;
under the ocaml target it runs in `Ui.Test`, whose `once` handle is threaded through every step and ended by
`Ui.Test.stop`, and whose fetches complete only by `Ui.Test.respond`, so nothing touches the network. Their tests run
through `nl test`; `main` prints `== html`, `== log` and `== world` of one scripted run, and `nl/tests/e2e/ui-test`
pins all three outputs and the refused fixtures of `nl/tests/unit/ui/`.

| file | what it shows |
|---|---|
| `ui-bulk-email.nl` | a bulk send keyed by the recipient-set descriptor: two `Send`s or two clicks give one pending POST, and a `Send` after the 200 none (the reducer guards `Loading` and `Ready` of the same set; the disabled button is a courtesy); a 2xx count is the status line "sent to N recipients"; a POST whose outcome is Unknown (`In-doubt`) says "may have been sent" instead of inviting a resend, a `Refused` one "not sent"; an `Idempotency-Key` header for the retry |
| `ui-register.nl` | an event RSVP: the admin's description through `Ui.html (Html.of-req …)` (a `<script>` is text), the banner through the one counted `Html.raw` (`trust.provenance` 1); the registration keyed by event id, one fetch per double click, and spots dropped once, in update, when the slot goes from `Loading` to `Ready` (a duplicate `respond` is not pending); an `In-doubt` failure says "may have registered", a `Refused` one "not registered" |
| `ui-done-tasks.nl` | a done-tasks list in a `(Ui.slot (tuple int string) (list task))` keyed by (account, range), its URL built by `Url.with-param` from a literal: a second range supersedes the first (the runtime aborts it, its `Lost "superseded"` and its late answer are dropped by key), so only the year rows show; a 500 is `(Failed _ (Decode "status 500") _)` and the same range loads again |
