# 06. Refinement types

Normative section. MUST/SHOULD/MAY as in RFC 2119. Syntax is that of 02; where this file and 02/03 disagree, 02/03 win and the disagreement is listed under "Spec gaps" at the end.

## 1. Overview

A refinement type `{x : T | p}` is the base type `T` restricted to the values that satisfy predicate `p`. It is written in type position only (02 §3.2). Refinements are checked statically by generating verification conditions (VCs) that Z3 discharges, and they are erased completely before emission (§8). The design follows Liquid Haskell and Flux: a quantifier-free logic, measures as the only way to talk about data structures, liquid inference for locals, and mandatory signatures at top-level boundaries (03 §4.3).

Design invariant: every VC is quantifier-free and in QF_UFLIA (linear integer arithmetic, uninterpreted functions, booleans, equality). Rationale: the fragment is decidable, Z3 decides it quickly and reproducibly, and quantifier instantiation is the main source of proof brittleness in F* and Dafny.

The obligations this file discharges include those stated elsewhere: nonzero divisors for `/` and `mod` (02 §4, 03 §9), array bounds for `Array.get!`/`Iarray.get!` (03 §7), the refined prelude `.nli` items (03 §10, §13 below), `(requires p)`/`(ensures p)` contracts (05 §3), and `(decreases e)` measures (04 §2).

## 2. The logic

### 2.1 Theories

- The checker MUST encode every VC in QF_UFLIA.
- Every variant, record, abstract type, `string`, `char`, `(list a)`, `(array a)` and `(iarray a)` MUST be encoded as an uninterpreted sort. The logic knows only equality and measure applications on such a sort. A sort is the type with its arguments applied (`list<int>` and `list<char>` are different sorts), so a polymorphic measure such as `len` is one function symbol per sort it is used at. Z3's datatype and sequence theories are not used: their behaviour is less predictable, and measures cover the practical needs.
- The array theory MUST NOT be exposed in the user logic. Arrays are described through the built-in measure `alen` (length), never through their contents. Rationale: array-theory VCs need extensionality and select/store reasoning, which pushes towards quantifiers.
- Floats MUST NOT appear in predicates. A `float` binder carries no refinement.
- The time types (`Instant.t`, `Duration.t`, `Date.t`, `Datetime.t`, `Tz.t`, `Eio.Mono.stamp`; 03 §4.9) are abstract types, so each is an uninterpreted sort. A binder of one of them carries no fact: there is no measure over an instant, `(Instant.before? a b)` is not usable in a predicate, and no accessor result carries a range (`Datetime.month` is a plain `int`; `Date.of-ymd?` returns `option` rather than a refined date). Out-of-range input is `None`. A refinement measure over instants is not provided (09 §3.8).
- The `Sql` handle types (`Sql.query`, `Sql.conn`, `Sql.pool`, `Sql.value`, `Sql.row`; 03 §4.10) are abstract types, so each is an uninterpreted sort and `=`, `<` and `compare` on them, or on a type that contains one, are `type/not-comparable` ("the Sql handle type Sql.query", hint "compare the decoded rows, not the handles"). The decoded records of a `sql-row` deriver are ordinary records. A query's text, kind and parameters carry no refinement fact; the static pass of 03 §4.10 is not a verification condition. The exception: a query literal of a file that imports an SQL policy (03 §4.10 "Policies") produces access obligations of its own encoding (QF_UFLIA, `Int` for integer-like SQL values, one uninterpreted sort per other type family, NULL as boolean pairs), sent to the file's z3 under §9's protocol, rlimit, cache and `--budget`; they are reported as `sql/policy-*` codes (10 §4), an exhausted budget as `sql/policy-unproved` ("timeout"), never as `refine/*`, and they never meet the program's own refinements. `Decimal.cents`-typed columns keep their refinement through the hooks of 08 §3.3 (a `(option Decimal.*)` payload read from a field does not: 09 §3.13).
- Finite sets are excluded from v0 (Close tradeoff 1).

### 2.2 Integers and overflow

`int` is 63-bit and wraps on overflow (03 §4.1); under `--target melange` it is 32-bit, and the bounds below follow the target. The logic's `int` is ℤ. The checker MUST bridge the two soundly:

- Every `int` binder carries the implicit fact `(in_range v)`, where `(in_range e)` abbreviates `(and (<= min_int e) (<= e max_int))`, `min_int` = -2^62, `max_int` = 2^62 - 1 under `--target ocaml`, and `min_int` = -2^31, `max_int` = 2^31 - 1 under `--target melange`. The bounds appear in the solver preamble (`%in_range`) and in the Liquid evaluator (`In_range`, which Houdini pruning and the counter-example display use), and the proof cache key hashes the preamble, so it includes them: a result proved for one target is not reused for the other, within a process or through `nl serve`. The overflow bridge for products, the facts of §2.5 and the other rules below hold on both targets; a literal outside the target's range is `emit/target-int` before the checker sees it (03 §4.1).
- A program-level `(+ x y)`, `(- x y)`, `(neg x)`, or `(* n x)` / `(* x n)` with a literal `n` gets the result refinement `(if (in_range E) (= v E) true)` together with `(in_range v)`, where `E` is the same term in ℤ.
- A program-level `(* x y)` with neither side a literal yields `(= v (mulw x y))` together with `(in_range v)` and the ground bridge `(=> (in_range (mul x y)) (= (mulw x y) (mul x y)))`, where `mulw` is an uninterpreted symbol for the wrapped product and `mul` denotes multiplication in ℤ. Two identical products stay congruent through `mulw`, and the product is exact whenever it is in range. The facts of §2.5 are theorems about `mul`, never about `mulw`, so `in_range` of the wrapped result never contradicts a large ℤ product. A product in a callee's contract whose operand becomes a literal by substitution keeps its `mul` term and gains the link `(= (mul k y) (* k y))` (added as a hypothesis beside every obligation that mentions it, whether in a result fact, a payload refinement or a precondition goal), so congruence with other products of the same operands survives and the literal scaling is linear. `/` and `mod` with a non-literal divisor stay uninterpreted (`div`, `rem`) after the nonzero-divisor obligation (§6) is discharged.
- Refinement aliases of a prelude or user `.nli` file (`(type cents {v : int | …})`, 11 §6) are expanded like local aliases, in that file's own scope; a `.nli` `val` whose signature names one is a refined item (§4.1 item 4, §8), and the alias itself is not counted. A prelude alias emits its base type (§8 item 2).
- Known gap (runtime checks). Under `--runtime-checks` a predicate that mentions `(* a b)` is evaluated with wrapping arithmetic, as `+` already is, so a runtime check of a product can pass where its ℤ reading fails. `--runtime-checks` is refused under `--target melange` (11 §5): the instrumenter's constants are 63-bit. Static proofs are unaffected.
- Logic `/` and `mod` denote OCaml's truncating division and remainder (sign of the dividend), not SMT-LIB's Euclidean `div`/`mod`. The encoder MUST translate them accordingly.

Rationale: the encoding is sound under wrapping, generates no extra obligations for code that never mentions bounds, and becomes exact automatically whenever operands are bounded (money in cents, indices below `alen`). LH-style unbounded `Int` is unsound; checking every operation for overflow floods unannotated code with failures (Close tradeoff 2).

### 2.3 Predicate grammar

```
p ::= true | false | x                         ; x a bool binder
    | (not p) | (and p p+) | (or p p+)
    | (=> p p) | (<=> p p)                     ; implication, iff (02 §4)
    | (if p p p)
    | (= e e) | (<> e e)                       ; every sort; (= p q) on bool is iff
    | (< e e) | (<= e e) | (> e e) | (>= e e)  ; int only
    | (m e*)                                   ; bool-valued measure
    | (q e*)                                   ; inline predicate (§2.4), expanded
    | (forall ((x : T)) e p)                   ; every element of the list e satisfies p
    | (exists ((x : T)) e p)                   ; some element of the list e satisfies p
e ::= n | x | c                                ; int literal, binder, logic constant (§2.4)
    | (+ e e) | (- e e) | (neg e)
    | (* k e) | (* e k) | (/ e k) | (mod e k)  ; k a nonzero literal or logic constant
    | (* e e)                                  ; product of two terms, denotes mul (§2.5)
    | (m e*)                                   ; measure application
    | (. e f)                                  ; immutable record field (§3.3)
    | (if p e e)
    | (sum ((x : T)) e e)                      ; the sum of the int body over the list e
```

Restrictions (all MUST; violations are `refine/bad-pred`):
- No quantifiers and no lambdas, except the bounded list quantifiers below. Function-typed values never appear in predicates.
- The only applications are measures, inline predicates and the internal `mul`/`div`/`rem`. A divisor MUST be a nonzero literal or logic constant (`refine/bad-pred`, ``non-literal divisor `y` in `(/ x y)` ``); a product of two terms is allowed (§2.5). Ordinary program functions MUST NOT be called; that would require reflection, which v0 does not have (§12). `(partial)` functions are excluded a fortiori (`total/partial-in-logic`, 04 §5).
- Physical equality does not exist (03 §5).
- Every binder in `p` MUST be in scope: the refined binder, an earlier named argument of the same arrow (02 §3.2 `argty`), a parameter of the enclosing `fn`, or a logic constant.
- The connectives are the program's operators (02 §4); `and` and `or` are n-ary in predicates.

Bounded list quantifiers. `forall`, `exists` and `sum` range over the elements of a list term `e` of sort `(list T)` (a binder, a field read, a measure application of list sort); `x : T` is in scope in the body only and shadows a binder of its name; `forall`/`exists` are `bool`, `sum` is an `int` (a ℤ term, §2.2). They are recognised by shape, a binder list `((x : T))` as the first argument, and are not reserved words: `(sum l)` still applies a measure named `sum`, and any other shape (`(forall ((i : int)) p)`) is "quantifier or lambda". They are written in refinements, `requires`, `ensures`, `assert`, `assume`, `invariant` and `pred` bodies; in program code `(forall ((x : T)) l p)` is `type/unbound` ("`forall` is a quantifier of the predicate grammar, not a program value").
- `T` MUST be the element type of the list (aliases and refinements aside): ``the binder of `forall` is `(x : string)` but `l` is a `(list int)` `` (`refine/bad-pred`, at the binder; in a contract, assert or `pred` the typer reports it as `type/mismatch`).
- No nesting: a quantifier in the body of another, directly or through a `pred`, is ``nested quantifiers are not supported in v0; declare a measure for the inner one``.
- The body MUST NOT mention the list term `e` itself (``the body of `forall` may not mention the list `l` itself; bind what you need to a parameter``, with the kind and the list as written); other fields of the same record, other binders and logic constants are fine: `(forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))`.
- Lowering: after every other expansion of the predicate (`pred` inlining, aliases, invariants), a quantifier becomes the application `(%forall_N e k1 … kn)` (`%exists_N`, `%sum_N`) of a generated measure (§3) over `(list T)`. Its parameters `k1 … kn` are the maximal atoms of the body other than `x`: a binder, or an immutable field chain on one (`(. o cap)`), deduplicated, in first-occurrence order. Its arms are `([] true) ((:: %x %t) (and p (%forall_N %t k…)))`, `([] false) ((:: %x %t) (or p (%exists_N %t k…)))`, `([] 0) ((:: %x %t) (+ e (%sum_N %t k…)))`: with no parameter it is lifted like any unparametric measure (§3.1), with parameters it is a parametric measure whose instances are §3.1a's; a sum whose body is non-negative by §3.2 (§3.1a for parameters) is non-negative. Two quantifiers with the same key (kind, element sort, parameter sorts, the body with `x` and the parameters as positions) are the same measure, so a `pred` used by a callee's contract and by its caller gives one symbol, as do a signature and its module.
- Naming: `N` counts per kind from 1 in source order of each key's first occurrence, signatures (the file sig, named sigs, sig vals and invariants) before everything else, independent of the order of checking (the checker walks a file with quantifiers once to find them and once with the numbered names). A generated measure has no spelling: it is not callable, not listed by `nl vocab`, never emitted. Diagnostics show it as the sugar (hypotheses, goal, headline, `env`, counterexample keys); the SMT script uses the symbol; the obligation JSON's `defs` lists each one the obligation applies, ``"%forall_1 = (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))"`` (10 §1). Under `--runtime-checks` (§8) a quantifier runs as `List.for_all`, `List.exists`, or a `List.fold_left` sum.

Logic-transparent prelude functions. Contracts are typechecked as program expressions, so a predicate MAY call these prelude functions; each denotes the logic term shown (it is not a program-function call):

| Call | Logic meaning |
|---|---|
| `(List.length l)` | `(len l)` |
| `(Array.length a)` | `(alen a)` |
| `(String.length s)` | `(slen s)` |
| `(Int.abs x)` | `(if (< x 0) (neg x) x)` |
| `(Int.max x y)` | `(if (>= x y) x y)` |
| `(Int.min x y)` | `(if (<= x y) x y)` |

### 2.4 Auxiliary declarations

- `(pred name ((x : T) ...) p)` declares a non-recursive inline predicate. It is expanded at each use and never sent to Z3 as a function. It names things for the reader at zero solver cost. A `pred` is usable wherever a predicate is written: in a refinement type, in `requires`, `ensures`, `assert`, `assume`, `invariant`, and in the body of another `pred`, in any declaration order. A pred is not a program value: outside a predicate its name is `type/unbound`. A `pred` that reaches itself through other preds is `refine/bad-pred`, ``predicate `p` is recursive through `q` ``.
- Logic constants: a top-level `(val c : int n)` whose expression is an integer literal is usable in predicates as the constant `n`. No separate form exists.
- Refinement aliases are ordinary type aliases (02 §3.1 `tydef ::= type`): `(type nat {v : int | (<= 0 v)})`, `(type (nelist a) {l : (list a) | (> (len l) 0)})`.
- `(qualifier name ((v : T) (x : U) ...) p)` adds a candidate predicate to liquid inference in this module (§4.3). The first parameter stands for the value being refined; the others are instantiated with in-scope binders of matching sort.

### 2.5 Multiplication axiom instances

`(* a b)` with neither side a literal is the term `(mul a b)`, whose facts are ground instances of the theory of ℤ multiplication, never a quantified axiom or an NIA theory (§2.1 keeps QF_UFLIA). For every product `(mul a b)` that occurs in an obligation (hypotheses or goal) the checker adds these hypotheses, with the actual argument terms for `a` and `b`:
1. commutativity: `(= (mul a b) (mul b a))` (left out when `a` and `b` are the same term);
2. units and zero: `(=> (= a 0) (= (mul a b) 0))`, `(=> (= b 0) (= (mul a b) 0))`, `(=> (= a 1) (= (mul a b) b))`, `(=> (= b 1) (= (mul a b) a))`;
3. sign: `(=> (and (>= a 0) (>= b 0)) (>= (mul a b) 0))`, `(=> (and (>= a 0) (<= b 0)) (<= (mul a b) 0))`, `(=> (and (<= a 0) (>= b 0)) (<= (mul a b) 0))`, `(=> (and (<= a 0) (<= b 0)) (>= (mul a b) 0))`, `(=> (and (> a 0) (> b 0)) (> (mul a b) 0))`;
4. growth: `(=> (and (>= a 0) (>= b 1)) (>= (mul a b) a))`, `(=> (and (>= b 0) (>= a 1)) (>= (mul a b) b))`;
5. literal bounds: from the tightest literal upper bounds `(<= a A)`, `(<= b B)` among the top-level conjuncts of the hypotheses (`A, B >= 0`; `(>= A a)` counts too), `(=> (and (>= a 0) (>= b 0) (<= a A) (<= b B)) (<= (mul a b) A·B))`; likewise lower bounds `(>= a A')`, `(>= b B')` with `A', B' >= 0` give `(>= (mul a b) A'·B')`, left out when `A'·B' = 0` (the sign instance says as much). A strict literal bound counts as the integer bound it implies: `(< a K)` or `(> K a)` as `(<= a K-1)`, `(> a K)` or `(< K a)` as `(>= a K+1)`, so a positive bound written `{q : int | (> q 0)}` feeds the lower bound. `A·B` is folded to a literal with checked 63-bit arithmetic; an instance whose product overflows is skipped, which loses completeness only;
6. monotonicity: for two products that share an operand, `(=> (and (>= a 0) (<= b c)) (<= (mul a b) (mul a c)))` and the mirror, in both directions of `b`/`c`, against earlier products only.

A product thus gets at most 14 instances of its own (1–5), plus the monotonicity pairs. Instances are generated in the order of first occurrence in the obligation, deduplicated, and cut at 64 per obligation (generation stops at the cap). They appear in the obligation's `hypotheses` and in the proof-cache key (§9). The obligation JSON records the count as `mul_instances` when it is above 0 (§10). Every instance is a theorem of ℤ, so adding them is sound. What stays unprovable is anything that needs reasoning about products beyond these instances, for example `(= (mul (+ a 1) b) (+ (mul a b) b))`; `/` and `mod` by a non-literal divisor remain outside the grammar.

The liquid solver's queries (§4.3) carry the same instances, since each is a theorem; a product joined through a `let`-bound `match` (a κ join, §4.3) is then bounded like one in the body. A chained product `(* (* a b) c)` gets no literal-bound instance for the outer product: the inner product's temporary has only a derived bound, never a literal one among the facts, so a bound on the outer product needs the inner one returned by a `fn` with a refined result. This costs completeness only, never soundness.

## 3. Measures

```
(measure len ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (len t)))))
```

`len` (lists), `alen` (arrays and iarrays) and `slen` (strings) are prelude measures. Every user measure MUST satisfy (violations are `refine/bad-measure`):
1. Its first parameter's type is a variant, record or list ("a measure's first parameter must be a variant, record or list" when a measure has further parameters). It MAY have n ≥ 0 further *extra parameters* `(k1 : S1) … (kn : Sn)`, each `Si` `int`, `bool` or a declared non-GADT type ("extra measure parameter `k` must be `int`, `bool` or a declared type"): `(measure all_le ((l : (list int)) (k : int)) : bool ..)`.
2. Its body is a single, syntactically exhaustive `match` on the first parameter: `(measure m ((x : T) (k1 : S1) .. (kn : Sn)) : int (match x (pat e) ..))`, each arm a pattern and a predicate term, with no `let` or `if` around the `match`.
3. Each arm body (and guard) is a term of the predicate grammar (§2.3) over the arm's pattern variables, the first parameter and the extra parameters: a divisor is a nonzero literal or logic constant (a product of two terms is a term, §2.5), and a `let`, a constructor value or a program call is not a term. No arm reads a mutable field, by a record pattern or by `(. x f)` at any depth ("arm reads mutable field `f`", §3.3): a measure is a pure function of its argument. It applies measures, including the one being defined, only to pattern variables bound in that arm, so recursion is structural by construction. An application of a parametric measure passes its extra arguments after the pattern variable: the measure being defined passes exactly `k1 … kn`, in order, unchanged (the *pass-through rule*, "recursive application of `m` must pass its extra parameters unchanged"), so every unfolding is ground; another parametric measure takes any term of the arm as an extra argument. Names resolve by binding: a call of anything other than a measure or a grammar function (a program function, a function-valued pattern variable) is not a measure application, even when it is spelled like one.
4. Its result sort is `int`, `bool`, or an uninterpreted sort.

A top-level user measure MUST NOT be named `len`, `alen` or `slen` (`refine/bad-measure`, "measure name `len` is reserved for the prelude measure"): those names are the prelude measures. An arm body MAY apply them (and the logic-transparent `List.length`, `Array.length`, `String.length` of §2.3) to any term of the arm, since they are not defined by the measure: `(match r ({items} (len items)))`.

A measure may multiply: `(measure line_total ((l : line)) : int (match l ({qty unit_price} (* qty unit_price))))` is accepted, and `line_total` is transparent (§3.1), so `(= (line_total l) (* (. l qty) (. l unit_price)))` holds at every `line`. Two limits of v0 inside a measure body: the automatic `is-C` measures of §3.2 cannot be applied (`type/unbound`; write a helper measure over the constructor's own match instead), and a variant held in a record field needs a measure of its own, applied to the field in the arm: `(match a ({used} used))` reads a field, it does not look through a variant (a nested `match` on the field, or `(. a kind)` as the scrutinee, is `refine/bad-measure`).

These conditions make every measure total and terminating without the 04 machinery, and make lifting local.

### 3.1 Lifting

A measure is never sent to Z3 as a recursive definition. Instead:
- Each measure becomes a fresh uninterpreted function symbol.
- Each constructor gets a strengthened result type conjoining one equation per measure, e.g. `(:: h t) : {v : (list a) | (= (len v) (+ 1 (len t)))}` and `[] : {v : (list a) | (= (len v) 0)}`.
- A `match` on `x` adds the arm's equations, instantiated for `x`, to the hypotheses of that arm.
- A measure whose body is a single `match` arm over a record pattern, and which does not apply itself, is *transparent*: at every binder `x` of that record type in scope, `(= (m x) e)` is a hypothesis, where `e` is the arm body with each field variable `f` read as `(. x f)` (Example 6: `(= (quota c) (. c left))`).

A parametric measure (extra parameters, §3) is the uninterpreted symbol `m` of arity 1+n, applied `(m e e1 … en)` in predicates with each `ei` of sort `Si` ("measure `m` takes N extra arguments" otherwise, `refine/bad-pred`). It gets none of the equations above at the constructor or match site, since its extra arguments are not known there, and none of the automatic facts of §3.2 at binders. Instead the checker records a *constructor fact* `(v, C, args)` beside the hypotheses at every constructor application, every cell of a list literal, every constructor pattern of a `match` arm (`v` the scrutinee, `args` the pattern variables) and, in a later arm after an unguarded `(:: x y)` arm, `(v, [], ())`; constructor facts are not hypotheses and are never serialised, and the instances of §3.1a are generated from them. A measure with no extra parameters is lifted exactly as above.

### 3.1a Parametric-measure instances

At obligation time the checker turns constructor facts into hypotheses, as it does the §2.5 product instances. For every application `(m v k1 … kn)` of a parametric measure that occurs in the obligation (hypotheses or goal), in order of first occurrence (outer before inner, left to right):
1. for every constructor fact `(w, C, args)` whose value `w` is in `v`'s class, the arm equation of `m` for `C`, instantiated with `v`, `args` and the actual `k1 … kn` (pattern variables and extra parameters substituted simultaneously): `(<=> (all_le v b) (and (<= h b) (all_le t b)))`. Nothing for a refutable or guarded arm, as in §3.1. The recursive application in the arm is `(m t k1 … kn)` by the pass-through rule (§3), so the instance is ground;
2. `(>= (m v k1 … kn) 0)` when `m` is a non-negative `int` measure (§3.2) independently of its extra parameters;
3. for a transparent parametric measure over a record (§3.1), declared in the obligation's module or an enclosing one, `(= (m v k1 … kn) e)`, `e` the arm body with each field variable `f` as `(. v f)` and each extra parameter as its argument.

Matching is modulo the hypotheses' equalities: the classes are those of the top-level `(= a b)` hypotheses (conjuncts of a top-level `and` included, nothing under `=>`, `or`, `not`, `<=>` or `if`) whose sides have an uninterpreted sort, the representative of a class its first-occurring term. A constructor fact on any member serves every member, and the instance is stated on the term that occurs in the application, never on the representative. This is what makes a `let` alias, a record pattern and `{o with lines (:: l (. o lines))}` (whose update gives `(= (. v lines) %k)` with the fact on `%k`) unfold.

The same rule then applies to the applications the new instances introduce (`(m t k1 … kn)` when `t` has a constructor fact), round after round. Instances are deduplicated and cut at 64 per obligation, a cap separate from §2.5's; generation stops at the cap, in the deterministic order above. The field reads an instance introduces get the facts an obligation's own reads get (§3.3, `in_range`, non-negativity, the field's declared refinement). An abstract measure (§7.5) yields no instance outside its module, and an instance that applies one there is left out, as its constructor equations are. Instances are hypotheses: they appear in the obligation's `hypotheses` and in the proof-cache key (§9), and the obligation JSON records their count as `measure_instances` when it is above 0 (§10). The liquid solver's queries carry them too, from the constructor facts of each clause's context; §2.5's instances are generated after them and see them. Every instance is a consequence of the measure's definition at a value whose head constructor is known, so adding them is sound. A parametric measure of a value nothing is known of (a bare parameter, never matched or constructed) does not unfold; the first fix is then `match_to_unfold`.

Other measures unfold exactly once, at constructors and pattern matches. No quantified axioms are needed; a proof that needs deeper unfolding says so by matching again (fix kind `match_to_unfold`, §10). This keeps the solver's work predictable.

### 3.2 Automatic measures

The checker generates without declaration:
- `is-C` for every constructor `C` of a user variant: `(is-Some o)`, `(is-Leaf t)`.
- A non-negativity fact for every measure whose arms provably return values `>= 0` (for `len`: `(>= (len l) 0)`): every arm body is a sum of literals `>= 0` and applications of non-negative measures. For a parametric measure the parts may also be products, `(* a b)` and `(* k a)` with `k >= 0`, of such parts; a part that mentions an extra parameter is not non-negative, so the fact never depends on the extra arguments. A parametric measure's fact is not emitted at binders but per application, by §3.1a.

### 3.3 Record fields

An immutable record field `f` is usable in predicates as `(. e f)`. Construction `{f1 e1 ... fn en}` yields `(= (. v fi) ei)` for every field; update `{r with f e}` yields `(= (. v f) e)` and `(= (. v g) (. r g))` for every other field `g`. Mutable fields MUST NOT appear in predicates (§7.6).

### 3.4 Executability

A measure MAY be called from program code; it is then emitted as an ordinary OCaml function. Its body is checked like a `fn`'s (its built-in obligations of §6 included). Because the logic computes in ℤ and emitted code wraps, an `int`-valued call `(m x)` from program code gets the guarded result of §2.2: `(if (in_range (m x)) (= v (m x)) true)`.

## 4. Annotations, attributes and inference

### 4.1 What MUST be annotated

1. Every top-level `fn` and `val` has a full signature (03 §2.1). Refinements are optional; an omitted refinement means `true`.
2. Every `val` in a `sig`.
3. Every `letrec` function whose parameters or result carry refinements MUST annotate them (03 §2.1). Refinements of `letrec` functions are never inferred: an unannotated `letrec` parameter or result is refined by `true` (Close tradeoff 3).
4. Every refinement in an interop `.nli` item (11 §6). These refinements are trusted, checked at runtime under `--runtime-checks` (05 §3), and listed in the trust report (§8). A `val` that merely names a refined alias of its `.nli` file (`(val parse-cents? : (-> string (option cents)))`) is such an item: the alias is expanded in the signature, resolved in that file's own scope, and the item is counted once in `nli_refined`.

### 4.2 Contract attributes

Attributes follow the return type (03 §2.2):
- `(requires p)`: `p` over the parameters; equivalent to conjoining `p` onto the precondition.
- `(ensures p)`: `p` over the parameters and `result`, which names the return value; equivalent to the return type `{result : R | p}` conjoined with any refinement already on `R`. It is obliged at every return point, a `unit` result included (`()`, a write, an `assert`/`assume` in tail position): there `p` speaks of the parameters only and is proved under the hypotheses of that path. Likewise a refinement on a `unit` type itself, `{u : unit | p}`, is obliged wherever a unit value meets it (a result, a record field, a constructor payload, a list element, an argument), never assumed unchecked.
- `(budget n)`: the solver resource limit for every obligation of this function (§9).
- `(decreases e)`: owned by 04 §2; it generates the obligations of §6.

In signatures, refinements are written on named arrow arguments: `(val f : (-> (x : {x : int | (<= 0 x)}) {r : int | (< r x)}))`.

### 4.3 Inference

The checker infers refinements for `let`-bound locals, non-recursive lambdas, instantiations of polymorphic type variables at call sites, and `match`/`if` join points. A callee's type variable (a refined prelude item, an unrefined polymorphic prelude item such as `List.map`, or a user `fn`) is instantiated with the written refined type of what it stands for: an argument variable at an invariant position (a cell's contents, an arrow) first, then the expected result type, then an argument variable at a covariant position; every argument is then checked against that instantiation, and the result has it. So `(List.map clamp ds)` over `(list digit)` with `clamp : (-> (d : digit) digit)` keeps `digit`, `(Array.get! a i)` of an `(array nat)` is a `nat`, and `(List.map (lambda (x) …) l)` gets its element refinement from the expected type. A type variable nothing known instantiates is unrefined, except that a result that is the whole type variable is a κ fed by the arguments at that type (§7.3).

Inference follows Rondon, Kawaguchi and Jhala, *Liquid Types* (PLDI'08). Each unknown refinement becomes a κ-variable; constraints become Horn clauses, solved by iterative weakening over a finite candidate set Q (predicate abstraction). Q MUST consist of exactly:
- the templates `(op v x)`, `(op v n)` and `(op (m v) (m x))`, with `op` ∈ {`=`, `<>`, `<`, `<=`, `>`, `>=`}, `n` ∈ {0, 1}, `m` a measure in scope, `x` an in-scope binder of matching sort;
- the atoms of the current function's signature and of the signatures of its direct callees;
- the `(qualifier ...)` declarations of the module.

Candidates are instantiated over program binders only (parameters and locals in scope, not the checker's intermediate names), at most 64 instances per signature atom or qualifier, in a deterministic order: the `(op v x)` templates with `x` in scope order, then `(op v n)`, then the measure templates, then the atoms and qualifiers, each with operators in the order listed and assignments in lexicographic order. The `m` of the measure template ranges over the measures with an `int` or `bool` result, the automatic `is-C` measures (§3.2) excluded, and on a `bool` or uninterpreted sort only `=` and `<>` are used. A smaller Q only weakens a κ, which is sound; it can make a proof fail that a larger Q would find, and the fix is an annotation (`annotate_local`) or a `qualifier`.

Rationale: Liquid Haskell mines qualifiers from the whole module, so editing one signature changes what is inferred elsewhere. Restricting Q to what the function already depends on keeps incremental invalidation exact. Fixpoint solving terminates within O(|Q| · |κ|) weakening steps, which is the predictability argument for predicate abstraction over interpolation- or CHC-based search.

### 4.4 Unit of checking

Constraint generation and solving MUST be local to one top-level function. A `(test …)` or `(property …)` body is a unit too: a property's arguments are unknown values of their generators' element types (one binder each), so a fact a generator promises (`Gen.nat`) is stated by a guard, never assumed. A function sees only the declared signatures of other functions, never their bodies. Cost is linear in the number of functions, functions can be checked in parallel, and a body edit never re-checks a caller.

## 5. Proof steps

- `(assert p)` has type `unit`. It checks `p`, then assumes it for the rest of the enclosing scope (the remaining expressions of a `do`, the body of a `let`). It is erased. Agents SHOULD use it to split a hard VC; it is fix kind `add_assert_step`.
- `(assume p)` has type `unit` and is unchecked. Every `assume` MUST appear in the trust report. `--deny-assume` MUST turn every `assume` into the error `refine/assume-denied`.
- `(: e {v : T | p})`, an expression annotation with a refined type (an alias such as `nat` included), checks `e` against `p` (`refine/violated`, origin "annotation"), and the value then has the annotated type: `p` is assumed of it, like an `assert` of the value.
- `(unreachable)` has precondition `false` and any type. Matches MUST stay syntactically exhaustive (04 §1); a branch the refinements prove dead is written `(unreachable)` (Close tradeoff 4). Failure is `refine/unreachable`.
- `(lemma name ((x : T) …) (requires p)* (ensures q)+ body)` (02 §3.1) is a proof written as a function. It is a `fn` with result `unit`, checked like one (§4.4): the body is proved against the `ensures` under the `requires`, and a recursive call (structural, or under `(decreases e)`, 04 §2) gives the induction hypothesis through its callee facts. The body may use `match`, `let`, `if`, `do`, `assert`, `assume` (counted as usual), calls of lemmas and of total pure functions, and `()`. A lemma has at least one parameter (`parse/bad-form` "a lemma needs at least one parameter"; a parameterless fact belongs in an `assert`). A lemma must be total and pure, judged over everything it reaches: its body and, transitively, the bodies of the user fns, measures and vals it calls or names. Its call is erased, so partial correctness is not enough. **Call whitelist.** In a lemma body, and in every user fn it reaches, a call's head (and any function value the code passes on) must resolve statically to a top-level or module-level `fn`, `measure` or `lemma`, or to a prelude or `.nli` item marked `(pure)` and not `(partial)`. Each head is resolved in its own scope (a shadowing `let` makes the name local). Anything else is rejected: a parameter, a local binder, a field read, a `val`, a signature value (a functor parameter's, say) or a computed expression is `total/lemma-partial` "a lemma may call only top-level fns, lemmas and pure prelude items; `g` is a parameter" (… a local binding, a field read, a val, a signature value, a computed expression, a local lambda; "(in `f → g`)" when found in a callee); a prelude or `.nli` item not marked `(pure)`, such as `Array.set?`, is `total/lemma-impure` "… `Array.set?` is not pure". A function value the code passes on (an argument, a `let` right-hand side, a constructor payload, a record field) must likewise be a static name of a top-level `fn`/`measure` or a `(pure)` prelude item: anything else is `total/lemma-partial` "a lemma may pass only top-level fns and pure prelude items as functions; `e` is a local lambda" (… a parameter, a local binding, a field read, an application result, a computed function). Any `deref` in that code is `total/lemma-impure` ("reads mutable state"). **No function-carrying binder.** In that same code no binder (a parameter, a pattern variable, a `let`, a lambda parameter, a `letrec` member) may have a type that contains an arrow anywhere (lists, options, tuples, records and variants of functions included): `total/lemma-partial` "a lemma may not bind functions: `fs` has type `(list (-> int int))`". Likewise every reference in that code (a global `val`, a signature or functor value, an `open`ed name) whose type contains an arrow anywhere is rejected unless it is a whitelisted static head in head position or passed directly as an argument: `total/lemma-partial` "a lemma may not use values that carry functions: `gfs` has type `(list (-> int int))`". A top-level `val` whose type contains an arrow is never whitelisted (it is data, not a declared fn); a `val` of a first-order type may be read. So a function cannot reach the code inside data and run through a `(pure)` prelude higher-order item; a whitelisted static head may still be passed directly as an argument (`(List.map Int.abs l)`). v0 restriction: a local `lambda` or `letrec` function may not be called, bound or passed in a lemma body. Besides, `total/lemma-partial` is "a lemma must be total" for a `(partial ..)` lemma and "a lemma must be total: `l` reaches the partial `p` through `f → g`" for a partial fn or `(todo ..)` it reaches; `total/lemma-impure` is "a lemma must be pure" for a capability or mutable parameter and "a lemma must be pure: `l` writes mutable state through `f`" for a write, a `parallel` block or a read of a global mutable `val` it reaches.
  - **Statement position.** A lemma is called only as a statement: outside a lemma body, a non-last element of a `do`; inside one, every unit-typed position (a `do` element, a `match` arm, an `if` branch, a `let` body, the body itself), so the inductive call `((:: h t) (lem t))` is a statement. Anywhere else (a value, a `let` right-hand side, an argument, a lambda body, the last element of a `do` outside a lemma, anywhere inside a `requires`, `ensures` or `assert`/`assume` predicate), and any reference to a lemma as a value, is `refine/lemma-in-value` "lemma `name` can only be called as a statement; its result is a proof, not a value". The call is checked as any call (argument refinements, `requires`, origin "precondition of lemma `name`"), and its `ensures`, instantiated with the arguments, are hypotheses for the rest of the scope. A body that fails its `ensures` is `refine/postcondition` with origin "postcondition of lemma `name`".
  - **Atom arguments.** Each argument of a lemma call is a binder, a literal or a chain of immutable field reads on a binder; anything else is `refine/lemma-arg` "a lemma argument must be a binder, a literal or an immutable field read; bind `e` with `let` first". Erasing the call (§8 item 2) then removes nothing that could fail, diverge or have an effect.
  - **Signatures.** A `sig` (named, inline, a file's or a functor parameter's) may declare `(lemma name ((x : T) …) (requires p)* (ensures q)+)` without a body: clients assume its `ensures` at a call, as for a `fn`. The implementing module defines it with a `lemma` and is checked against it; a lemma cannot be exported as a `val`, and a `val` cannot implement a lemma (`type/mismatch`). A bodiless lemma in a `.nli` file (11 §6) is an assumption (§8 item 4).

## 6. Built-in obligations

- `(/ a b)` and `(mod a b)` require `(<> b 0)` (02 §4, 03 §9). Without a proof, use `(div? a b) : (option int)`. Used as a value (unsaturated: `(List.map (/ 10) l)`, `(let ((d /)) …)`), `/` and `mod` are `(lambda (a d) (/ a d))` at the type `(-> (a : int) (d : {d : int | (<> d 0)}) int)` of §13: a missing divisor has no hypothesis, so the obligation fails (`refine/precondition`, "the divisor of `/` used as a value") unless it is passed as an argument to a parameter whose arrow type refines the divisor (returned, or annotated, at such an arrow type it still obliges).
- `(Array.get! a i)` requires `(and (<= 0 i) (< i (alen a)))` (03 §7); `(Array.get? a i)` returns `option`.
- Prelude functions marked `!` carry their refinement in their signature, e.g. `Array.set! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e unit)` (03 §10, §13). The v0 prelude has no `List.hd!`, `List.nth!` or `String.get!`; a total head over a non-empty list is user code (Example 3), and the `?` variants return `option`.
- `len`, `alen` and `slen` are in scope in `requires`, `ensures`, `assert`, `assume` and `decreases`.
- `(decreases e)` (04 §2): `(<= 0 e')` and then `(< e' e)` at every recursive call, mates of a group included, under the call's path condition, where `e'` is `e` with the call's arguments substituted. There is no obligation on entry. Failure is `refine/decreases`.

Argument obligations at call sites fail with `refine/precondition`; result obligations with `refine/postcondition`; every other subtyping obligation (refined constructor arguments, writes to refined mutable cells, signature ascription, `invariant`, expression annotations) with `refine/violated`.

## 7. Interaction with the rest of the language

### 7.1 Variants and records
Constructor arguments and record fields MAY be refined: `(type parse_error (| (BadChar char) (TooLong {n : int | (> n max_digits)})))`. The refinement is checked at construction and assumed at matches and field accesses.

### 7.2 GADTs
Type-index equalities are handled by the unifier before refinement checking and never reach SMT: there is no constructor theory for a GADT (no `is-C` tag or selector), so a match on one adds no hypothesis about the scrutinee, and a GADT type's sort is uninterpreted. A locally abstract or arm-local type has its own uninterpreted sort, named by its id. Refinements on GADT indices are not allowed (03 §4.4). A constructor argument MAY be refined only when its refined type is closed (mentions no type variable): the refinement is an obligation at construction (`refine/violated`, "argument N of constructor C"); a refinement at the top of a closed argument type is also a hypothesis in the arm, as for a variant (§7.1), while nested refinements are enforced at construction only (v0). A refinement over a type variable is `refine/unsupported` at the constructor, and so is a refinement in an arrow argument's result or later parameter when an earlier named parameter's type mentions a constructor variable. A `measure` whose parameter has a GADT type is `refine/bad-measure`. No relation across sorts: inside a GADT arm a value of one sort may stand where another is expected (an arm body `n : int` of a match of type `a`; `y : a` used as an `int` where `a = int` holds); there the position, or the specification the value is checked against, gets a fresh unconstrained term of its own sort (sound: it only forgets), so a fact about `y` at sort `a` is not available where `y` is used as an `int`. One owner per kind of fact keeps both checkers simple.

### 7.3 Polymorphism
A type variable MAY be instantiated with a refined type; κ-variables are inferred at call sites. Measures may be polymorphic in element types (`len`). Polymorphism over predicates (abstract refinements, LH `<p>`) is out of scope.

### 7.4 Higher-order functions
Arrow types are dependent through named arguments: `(-> (x : nat) {v : int | (> v x)})`. Subtyping is contravariant in arguments and covariant in results. Functions are not values of the logic. A function value is checked wherever it flows into a refined arrow type (a call argument, a result, a record field, a constructor argument, an `option`, list or tuple component, a cell) whose declared type is a concrete refined arrow type: a `lambda` by its body, under the target's parameter refinements, against the target's result refinement; a named function, a refined prelude item or a binder of written arrow type by refined subtyping of its signature; any other function value fails (`refine/violated`, origin "function value"), since nothing is known of what it returns. At a polymorphic position, a type variable instantiated to a refined arrow (`(box (-> (x : int) pos))` for a `(box a)` field, `(array (-> (x : int) pos))` for `Array.make`), the function value is not checked: `refine/unsupported`, "annotate the arrow type". A function value flowing into an unrefined arrow type is not checked: nothing is assumed of it later.

### 7.5 Modules and abstract types
A `sig` MAY declare refined `val`s, bodiless measures on its abstract types, and invariants:
```
(measure quota ((c : (conn opened))) : int)
(invariant ((c : (conn opened))) (<= 0 (quota c)))
```
An abstract measure is uninterpreted for clients and defined (with a body) inside the module. The checker MUST prove an invariant at every point where the module produces a value of the type and assumes it for clients. Checking a module or functor argument against a sig is refined subtyping, per `val`. (Spec gap 2.)

### 7.6 Mutable state
The contents of a `ref`, `array` or mutable field are invariantly refined: given `(ref {v : int | p})`, every write MUST establish `p` and every read assumes it. A new cell (`(ref e)`, `Array.make`, `Array.init`, `Array.of_list`) at an expected type `(ref {v : int | p})` or `(array {v : int | p})` has its contents checked against `p`, covariantly; invariance applies to aliasing an existing cell, which a new one is not. There are no strong updates and no flow-sensitive refinements on mutable cells. Array length is immutable, so `alen` is an ordinary measure. `(iarray T)` contents are immutable and refined covariantly like a list. Rationale: sound under aliasing without an ownership system.

### 7.7 Results and error rows
`result` is an ordinary type; its `Ok` component MAY be refined, and matching `(Ok v)` yields that refinement. Error rows (03 §6.1) have no interaction with refinements in v0: a row is not a sort of the logic, and the payload types of row constructors MUST be unrefined. Errors that carry evidence use a declared variant as the error type (03 §6.1 permits any type), e.g. `(Insufficient cents cents)` in Example 7.

### 7.8 Totality
Every function not marked `(partial)` terminates (04), so its `ensures` is total correctness. For a `(partial)` function a postcondition holds on return only; a diverging call satisfies it vacuously. This is sound under call-by-value because the logic never reflects functions. Process aborts (03 §6.2) are not returns.

In a recursive group with a `(decreases)` member, every member carries `(decreases)` or `(partial)` (04 §2; else `total/no-decrease`), and each call between measured members obliges the callee's measure at the arguments to be smaller than the caller's at its parameters. A `(partial)` member owes no obligation.

### 7.9 Parallelism
Grades (07) ignore refinements: the grade of `{x : T | p}` is the grade of `T`. The index passed to the body of `Par.for` is refined by its range (07 §6).

### 7.10 Optional and labelled parameters
Labels (03 §4.6) do not change what a refinement says; an optional parameter needs these rules. A `(?x : T)` parameter has body value `(option T)` and a defaulted `(?x : T = d)` has body value `T`; a written refinement of `T` is on the payload. In a written arrow (a `sig` or `.nli` `val`) a later component may not name an optional, and neither may a `.nli` `lemma` or `val` contract: `refine/bad-pred`, "an optional parameter `?x` may be absent and cannot be named by a later component" (sig and `.nli` items only; a definition's own contract naming an optional gets the generic `refine/bad-pred`). A dependent refinement on an optional is stated as a `requires` in the definition.

At a call the VC maps each argument to the parameter's body value: a positional or `~x` parameter takes the argument; a `?x` without default takes the option (an omitted argument is `None`, `Some e` is `Some e`); a defaulted `?x` takes the default when omitted (the literal when the default is a literal, the earlier parameter's term when it names one, otherwise a fresh value: sound, imprecise), `e` for `Some e`, and for `?x:e` is unconstrained beyond `T` (sound; a precondition on it then fails to prove, so pass `~x:v`). Inside the body a defaulted `x` is assumed to satisfy `T`. The definition carries one obligation, that the default satisfies `T`, reported as `refine/postcondition` (origin "the default of `?b` of `k`"). Sealed and imported callees have no defaults: they are seen option-level. The termination checker (04 §2) reads `Some e` passed to a defaulted parameter as `e`; an omitted default never proves a decrease.

A function with a non-default optional whose payload is refined and that is used as a value (first-class) must accept any value there: `refine/precondition`, "cannot show … for argument i". A function passed into a refined arrow with an optional component is `refine/unsupported`, "a function into a refined arrow with an optional component is not checked". Runtime checks (`--runtime-checks`, §8 item 3) for a non-default optional are `Nl_rt.check "…" (match n with Some v -> p v | None -> true)` at the definition and at a `.nli` call site; an omitted `.nli` optional is not checked.

## 8. Erasure, runtime checks and the trust report

1. Emitted OCaml MUST NOT depend on refinements. Compiling with `--no-refine` MUST produce byte-identical `.ml` to a default build. This is mechanically testable and guarantees zero runtime cost.
2. Refinement aliases emit their base type. Measures, `pred`, `qualifier`, `invariant`, `assert` and `assume` emit nothing, except that a measure called from program code is emitted as a function. Every `lemma` declaration, every bodiless signature lemma and every lemma-call statement (§5) emit nothing, unconditionally and before any check: the drop is syntactic (the declaration is a `lemma`; the call's head resolves to one), never a proof result, so `--no-refine` output is byte-identical, and the emitted OCaml equals that of the file with every lemma and lemma call deleted by hand. A measure that program code calls only inside lemma bodies is not emitted (except under `--runtime-checks`, whose checks may call it). `(unreachable)` emits `assert false`, a process abort if ever reached (03 §6.2).
3. Runtime checks are opt-in: the default build and `--no-refine` have none (item 1). `--runtime-checks` (05 §3; on for `nl test`) instruments `requires`, `ensures`, `assert`, refinements in top-level signatures (the top-level refinements of a parameter or result type, refinement aliases such as `nat` expanded) and refinements on `.nli` boundaries, using executable measures; a `pred` is expanded inline at each use (item 2: it emits nothing). It can change complexity (checking `len` is O(n)). Predicates over abstract measures with no implementation are skipped with the warning `refine/runtime-check-skipped`.
4. Trust report. Every build MUST report the counts of its trust surface in the summary line (the `trust` object of 10 §2: `assumed`, the `assume` sites, which are all the obligations admitted with `assume`; `nli_refined`, the distinct refined `.nli` items used; `partial`, the `(partial)` functions of 04 §2; `provenance`, the seventh field: the call sites of `Req.unchecked`, `Html.raw`, `Secret.reveal`, `Https.origin-of-config?` and `Https.get-url?` plus the distinct audited `.nli` items used, 11 §6; and, printed only when non-zero, `paid`, the `(paid n)` items of the imported user `.nli` files, and `nli_catch`, their items carrying any `(catch …)` kind, typed rows included, 11 §6, 10 §2; and, also only when non-zero, `sql_unchecked`, the SQL policy escapes: each `(sql-unchecked ..)` attribute of the file's vals, each `global-read`, `global` and `link` clause and bodiless `procedure` contract of its imported policies, and each snapshot FK into a `tenant` table that no clause checks and each constant producer of a policy TYPE in its mint module (`mint-constant`) and each imported `.nli` val that can hand the program a query, connection, pool or principal (`ocaml-sql`), then, each only when non-zero and in this order, `sql_hand`, the hand `Mssql.*` literals under a policy that the checker proved, not access-escaped (a literal a `(sql-queries ..)` form built is never counted here), `sql_built_unproved`, the built literals when z3 did not run (`--no-refine` or a missing z3): their trees passed `scoped_ok`, their texts were not proved (03 §4.10 "Built queries", "The guarantee" (i) to (iii) and "Trusted base"), and `sql_skipped`, the policy-covered hand query literals that `--no-refine` (or a missing z3) left undecided, 03 §4.10 "Policies" and "Built queries"; when z3 ran, `sql_built_unproved` and `sql_skipped` are 0, and when it did not, `sql_hand` is 0; `nl audit --sql` lists the escapes, one `built` or `built-failed` line per built query and one line per hand literal not escaped by `(sql-unchecked access ..)`, 10 §3). A lemma with a body is proved, not trusted; a bodiless lemma of a `.nli` file that the file calls counts under `assumed` (each distinct one once); one in a `sig` or a functor parameter's signature is proved by the module that implements it and is not counted. `nl audit --refine` lists each counted `.nli` lemma at its first use ("lemma `l` from `M.nli`"), and `--deny-assume` reports every call of one as `refine/assume-denied` ("lemma `l` is assumed from `M.nli`"). An unrefined user `.nli` item marked `(pure)` that lemma-reachable code calls or passes on is trusted for its totality and purity: it is not counted, but `nl audit --refine` lists it among the `nli` entries at its first use (`(val P.f : (-> int int) (pure))`). `nl audit --refine` MUST list each with location and text. This is the "proofs over tests" ledger. The per-change view is `nl scope` (10 §3): a snapshot of the review surface and a delta against a saved snapshot; it adds nothing to the summary line.

## 9. SMT budget and determinism

- Solver configuration: the Z3 version is pinned (01, Constraints). Options are fixed: `smt.random_seed=0`, `sat.random_seed=0`, `model=true`, logic `QF_UFLIA`. Same input, same answer.
- Solver process: one `z3` from PATH per checked file, started as `z3 -in -smt2 -memory:2048` (a 2048 MB cap besides the rlimit: an obligation over it is an error answer or a dead solver, `unknown`). Every obligation is sent after `(reset)` followed by the fixed options, its `rlimit` and `(set-logic QF_UFLIA)`, never under `push`/`pop`: Z3's `rlimit` consumption depends on earlier queries in the same context, so only a reset context gives "same input, same answer". Without one, every file the checker would run on is the error `refine/solver-missing` and the run exits 2; `--no-refine` needs no solver. A `z3` that does not report the pinned version is the warning `refine/solver-version`, once per file, and the check still runs.
- Budget: each obligation gets a deterministic resource limit (`rlimit`), default 5M units, overridable per function with `(budget n)` and for a whole run with `--budget N` (a function's `(budget n)` wins). A 10 s wall-clock cap is a safety net only. `rlimit` is machine-independent; wall time is not.
- An exhausted budget MUST be reported as the error `refine/timeout`, showing the obligation and the nearest split points for `assert`. A timeout is never treated as success and never a warning (01 anti-goals). The budget is exhausted when Z3 answers `unknown` with `(get-info :reason-unknown)` either `"canceled"` or `"max. resource limit exceeded"` (Z3 4.13.3 gives both, depending on where the limit is hit), or when the wall-clock cap fires. Any other `unknown` verdict is `refine/unproven`.
- Caching: obligations are canonicalised (binders α-renamed in order of first occurrence, hypotheses in generation order; the §2.5 and §3.1a instances are hypotheses like any other, while constructor facts never enter the script). The key is `SHA-256(canonical SMT-LIB ‖ z3-version ‖ options ‖ rlimit)`. The cache stores `unsat`, `sat` with its model, and `unknown`. Caching `unknown` is sound because `rlimit` is deterministic. A cached model is stored under the canonical names and given back under the names of the obligation that hits it, so a verdict's text never depends on the cache's history. `--no-cache` neither reads nor writes the cache.
- Overflow-only verdict (the ℤ-check). When an obligation is refuted (`sat-negation`), the checker queries it a second time with the preamble's `%in_range` defined as `true`: every program arithmetic equation then holds unconditionally and the logic is plain ℤ. `unsat` means the obligation holds in ℤ and fails only by wrap (`wrap_only`, §10); `sat`, `unknown` and a timeout leave the diagnostic as it was, and a timeout of the ℤ-check never becomes an error of its own. The query shares the obligation's `rlimit`, runs only on refuted obligations (a passing file costs nothing extra), and is cached under its own key: the canonical script differs by the `in_range := true` preamble, so the key rule above needs no change and a repeated check is free. The counterexample shown stays the wrapped one. The ℤ-check reuses liquid (κ) solutions and callee postconditions as they were solved under wrapping, and does not re-solve them. So a wrap-only failure inside an inferred local refinement is reported as an ordinary failure, and a fact proven under wrapping could make the ℤ-check `unsat` for a goal that is not valid in ℤ; the claim the checker makes is exactly "the ℤ-check was unsat".
- Incrementality: a function is re-checked iff its body, its signature, the signatures of its direct callees, or the measures, qualifiers and invariants it references change. With mandatory boundary signatures this dependency set is exact.

## 10. Diagnostics

Refinement errors use the diagnostic object of 10 §1. Beyond the common fields:
- `obligation`: `{origin, hypotheses[], goal, solver, verdict, rlimit}`, formulas as s-expressions in surface syntax (the ℤ product of a predicate or a §2.5 instance prints as `(mul a b)` here, as `(* a b)` in messages, fix titles and counterexample keys; a program product's value reads as its source text `(* a b)`, e.g. `(= (* a b) (mulw a b))` or the goal `(<= (* a b) 99)`, and there denotes the wrapped `mulw`, not `mul`; a consumer matching the two by string must read `(* a b)` in the JSON as the wrapped value). `origin` names the rule that produced the obligation. `verdict` is `sat-negation` or `unknown`. A refuted obligation (`sat-negation`) also carries `wrap_only`, a boolean: `true` when the ℤ-check of §9 was `unsat`, so the obligation holds in ℤ and fails only because the arithmetic may wrap. It does not appear on an `unknown` verdict. `mul_instances`, the number of §2.5 instances added, is present only when it is above 0; so is `measure_instances`, the number of §3.1a instances.
- `env`: every relevant binder with `name`, `type`, and the additional fields `refinement` and `source` (`declared`, `inferred`, or `callee: <name>`); at most 8 (10 §1).
- `counterexample`: present whenever `hypotheses ∧ ¬goal` is `sat`. `model` shows only values of `int`/`bool` binders and measure applications; values of uninterpreted sorts are opaque labels `<sort#k>`: the sort (a type with its arguments applied, `list<int>`; §2.1) and the index of the value in Z3's model; a label means only "some value of this sort", and two binders with the same label are equal in the model. It MUST carry `"may_be_spurious": true` whenever the abstraction is incomplete for this obligation (an uninterpreted `mul`/`mulw`/`div`/`rem` occurs, or a measure was not unfolded).
- Names: no checker-internal name appears in any text of a diagnostic (`message`, `obligation`, `env`, `expected`/`actual`, the model's keys, fix titles and edits). An intermediate value reads as its defining term, else its source text; a shadowed binder reads as written (its `env` entry has its span); a fresh argument reads as its parameter; a component of a value is named in the origin (`the result of `h`: an element`, `argument 1 of f: the contents`), with the refinement's own binder as the value; anything else reads `_`. Two model keys that read alike are numbered (`x`, `x (2)`). A goal that reads as a tautology because an intermediate value is shown as its defining term says which `(in_range …)` guard it needs.
- `fixes`: ranked, each with a `kind` among `strengthen_precondition`, `weaken_postcondition`, `guard_and_return_result`, `add_assert_step`, `add_measure`, `annotate_local`, `match_to_unfold`, `fold_opaque`, `bound_result`, `bound_length`, `bound_operand`, `raise_budget`. `raise_budget` MUST be ranked last.
- Wrap-only failures. When `wrap_only` is `true` the headline ends `; holds in ℤ, fails only because the arithmetic may wrap (06 §2.2)` (a secondary label on the same span when the tail would take the headline past 160 bytes), and `weaken_postcondition` is not offered where the failure is a postcondition. Three hint kinds (applicability `hint`, no edits; the checker does not compute `N`, the right bound is a business fact): `bound_result` ("add a bound to the ensures of `f`, e.g. (<= result N); a bound in the ensures carries through the recursion"), `bound_length` (when a `len`/`alen`/`slen` of a user binder occurs: "bound the length: (requires (<= (len ls) N)); the sum of N bounded elements then fits"), and `bound_operand` (for each `int` term under a `+`, `-` or `*` that no hypothesis bounds above: a parameter `x` gives "refine `x` with a range, e.g. {x : int | (and (<= 0 x) (<= x N))}", a field projection gives "refine the type of field `qty` of `line` with a range, e.g. …"). Ranking: for a postcondition or a result refinement (`refine/postcondition`, or `refine/violated` whose origin is "postcondition of ...") the wrap-only order is `bound_result`, `bound_length`, `bound_operand`, then `add_assert_step`, and nothing else. Every other wrap-only obligation (a precondition, a `decreases`, an `assert`) keeps its usual ranking and has the `bound_operand` hints appended.

Example: `mean` without a non-empty precondition (file `stats.nl`, Example 2 with `(list int)` in place of `(nelist int)`):

```json
{"schema":1,"code":"refine/precondition","severity":"error",
 "message":"cannot show (<> n 0) for the divisor of /; fails for (len xs)=0",
 "span":{"file":"stats.nl","start":180,"end":181,"line":6,"col":10,"end_line":6,"end_col":11,"path":[1,5,2,2]},
 "secondary":[{"span":{"file":"stats.nl","start":106,"end":116,"line":4,"col":17,"end_line":4,"end_col":27,"path":[1,2,0,2]},
               "label":"xs declared without a length refinement"}],
 "expected":"{d : int | (<> d 0)}","actual":"{n : int | (= n (len xs))}",
 "env":[{"name":"xs","type":"(list int)","refinement":"true","source":"declared"},
        {"name":"s","type":"int","refinement":"(if (in_range (sum-of xs)) (= s (sum-of xs)) true)","source":"inferred"},
        {"name":"n","type":"int","refinement":"(= n (len xs))","source":"callee: List.length"}],
 "obligation":{"origin":"precondition of argument 2 of /","hypotheses":["(>= (len xs) 0)","(= n (len xs))"],
               "goal":"(<> n 0)","solver":"z3","verdict":"sat-negation","rlimit":5000000},
 "counterexample":{"model":{"(len xs)":0,"n":0,"xs":"<list<int>#0>"},"may_be_spurious":false},
 "fixes":[
  {"kind":"strengthen_precondition","title":"require a non-empty list","applicability":"maybe","class":"local",
   "edits":[{"file":"stats.nl","path":[1,2,0,2],"replace":"{l : (list int) | (> (len l) 0)}"}]},
  {"kind":"guard_and_return_result","title":"return Error on the empty list","applicability":"hint","class":"structural",
   "edits":[{"file":"stats.nl","path":[1,5,2],"replace":"(if (= n 0) (Error Empty) (Ok (/ s n)))"}]},
  {"kind":"add_measure","title":"only if the needed fact is not expressible with existing measures","applicability":"hint","class":"local","edits":[]}],
 "related":{"doc":"nl-docs#refine/precondition","see":["refine/violated","refine/postcondition"]},
 "root_cause_id":"3c1f07"}
```

## 11. State machines and protocols

- Use phantom type parameters or GADT indices for finite control states (opened/closed, handshaking/established). These are checked by unification at no solver cost, with simple errors.
- Use refinements for quantitative state: counters, quotas, bytes remaining, sequence numbers, bounds. These are unbounded and would otherwise need type-level arithmetic.
- To combine them, make the state type abstract in a `sig`, give each phase its own phantom index, and attach an abstract measure plus an `invariant` for the numeric part (§13 Example 6).
- To enforce the protocol, declare the handle type `once` (03 §4.8). A transition then consumes the old handle and returns the new one: a second use of the old handle is `once/reused`, an error naming both sites, and a handle left unconsumed on some path is `once/dropped`, a warning naming the path. A read-only observer marks its parameter `(borrow c)`; a call to it reads the handle without consuming it. Values stay immutable, so `once` changes no emitted OCaml.

Example 6 with `once`. The same connection, with the quota read by a borrowed observer (the measure and `invariant` of §13 Example 6 combine with `once` as written there), and a `send` that can be refused:

```
(type live (| Live))
(type closed (| Closed))
(type send-err (| Quota-exhausted))

(module Conn
  (sig
    (type (conn s) once)
    (val connect : (-> string int (conn live)))
    (val quota : (-> (c : (conn live)) int) (borrow c))
    (val send : (-> (conn live) string (result (conn live) send-err)))
    (val close : (-> (conn live) (conn closed)))
    (val host-of : (-> (conn closed) string)))
  (type (conn s) once (record (host : string) (left : int)))
  (fn connect ((host : string) (q : int)) : (conn live) {host host left q})
  (fn quota ((c : (conn live))) : int (borrow c) (. c left))
  (fn send ((c : (conn live)) (msg : string)) : (result (conn live) send-err)
    (match c ({host left} (if (> left 0) (Ok {host host left (- left 1)}) (Error Quota-exhausted)))))
  (fn close ((c : (conn live))) : (conn closed) (match c ({host left} {host host left left})))
  (fn host-of ((c : (conn closed))) : string (match c ({host} host))))

(fn send-two ((c : (Conn.conn live)) (a : string) (b : string)) : (result (Conn.conn closed) send-err)
  (let? ((c1 (Conn.send c a))
         (c2 (Conn.send c1 b)))
    (Ok (Conn.close c2))))

(fn report ((c : (Conn.conn live))) : string
  (let ((q (Conn.quota c)))
    (^ (Conn.host-of (Conn.close c)) (^ " had " (Int.to_string q)))))
```

- `report` reads `c` through `quota` and then consumes it with `close`: one use. Reading it after `close` would be `once/reused`.
- Sending on the stale handle, `(c2 (Conn.send c "b"))` in place of `(c2 (Conn.send c1 b))`, is `once/reused` at the second `c`, with the message "`c` was consumed at L:C; used again here" (L:C is the first `send`'s argument). `c1`, now never consumed, is also `once/dropped`.
- Without `once` on `conn` the same stale send type-checks, and the default-on `lint/consume-once` (03 §4.8, 10 §4) warns at the second `c` that it is used after `Conn.send` moved it to a new state, naming `once` as the fix.
- Inside `Conn`, matching `c` or reading its field consumes it (03 §4.8); the fields themselves are not `once`.

Brackets. A resource lent to a callback takes one of two shapes: the OCaml-side bracket, a `.nli` val (first below), and the nl-side bracket, a `fn` whose callback returns the handle beside its result (second below).

```
(val using : (-> pool (-> (conn out) a) a) (audit "..."))
(fn with-conn ((p : Pool.pool) (k : (-> (Pool.conn Pool.out) (tuple (Pool.conn Pool.out) a)))) : a
  (match (k (Pool.acquire p))
    ((tuple c r) (do (if (Pool.healthy c) (Pool.release p c) (Pool.discard p c)) r))))
```

In both, `a` is not `(affine a)`, so `a` cannot be instantiated by a once type: a callback that returns the handle, a once wrapper of it, or another handle through its result is `once/polymorphic` at the call ("`with-conn` is not affine in `a`"). Never write `(affine a)` on a bracket. In the OCaml-side shape the OCaml code releases the connection however the callback ends, and the callback ends its use with an explicit drop, `(let ((_ c)) r)`. In the nl-side shape the callback hands the handle back beside its result, and the bracket releases it, or discards it when it is broken. The nl-side bracket does not release on an exception: if a shim raises inside `k`, the handle is neither released nor discarded, so release on every exit needs the OCaml-side shape. A bracket written in nl that needs the handle both for `k` and for `release` must use the second shape: with `k : (-> (conn out) a)`, the release after `(k c)` is `once/reused`. `examples/typestate-pool.nl` is the nl-side bracket; its refused companions are in `nl/tests/unit/once/examples/`.

Outcome and idempotency keys. A `.nli` val that performs a network write returns `(Outcome.t resp err)` (03 §10, prelude `outcome.nli`): `Outcome.Done` completed, `Outcome.Refused` was rejected before it ran, and `Outcome.Unknown` may have taken effect (a timeout or reset after the body was written). Only the shim can tell `Refused` from `Unknown`, so it classifies; `(catch string)` cannot (11 §6). Such a val takes an `Idem.key`, built by `Idem.of-parts` from the parts that identify the action (a record reference and the action's name, never an attempt counter), so a retry after `Unknown` repeats the same request and the remote side deduplicates it. In the state machine, an `Unknown` answer is either retried under the same key, which the remote side deduplicates, or kept as its own in-doubt state:

```
(match (Parts.reserve cfg k part)
  ((Outcome.Done h) (Outcome.Done h))
  ((Outcome.Refused e) (Outcome.Refused e))
  ((Outcome.Unknown e) (if (> left 0) (attempt cfg k part (- left 1)) (Outcome.Unknown e))))
```

A bounded retry (here under a `decreases` measure) can still end in `Unknown`, so its caller keeps an arm for it; in `examples/typestate-repair.nl` that arm hands the unspent consent back. An in-doubt state is left only by a reconciling transition: it looks the key up, itself an `Outcome`, and a definite answer moves the handle on while a failed lookup keeps it in doubt.

A handle moves through typed states; `examples/typestate-repair.nl` shows the full machine: a bike that is booked in, priced against its owner's budget, given a consent that one parts reservation spends, and then fitted, kept waiting for its part, or handed back unrepaired. `examples/typestate-charge.nl` is a card charge whose pending handle is confirmed or refunded on both paths of the write that follows it. Its `let?` form, which forgets the refund, is the `once/dropped` warning. `examples/typestate-response.nl` is an HTTP response that cannot be written after it is finished.

What `once` does not do. Using a handle at most once is the error; using it exactly once is only a warning (`once/dropped`), because the Error path of `let?` would make exactly-once refuse ordinary code. Once values do not enter containers (`once/in-container`), so a pool's free list stays on the OCaml side. Borrowing is one level deep (no borrowed fields of fields). A closure may not capture a once value (`once/captured`), and a partial application may not hold one (`once/partial`). `let?` and `match` binders are not generalised. 09 §3.14 lists what is not provided, linear (exactly-once) protocols among them.

Provenance by phantom index (money, identities). A value's origin can ride in a phantom parameter on an abstract type, at no solver cost:

```
(module Money
  (sig (type client)
       (type db)
       (type (t p))
       (val of-client : (-> int (option (t client))))
       (val of-db : (-> int (t db)))
       (val add : (-> (t p) (t p) (t p)))
       (val to-int : (-> (t p) int)))
  (type (t p) (record (cents : int)))
  ...)
```

`(t client)` and `(t db)` are distinct, so a client-supplied amount cannot be passed where a database amount is demanded, and `add` cannot mix them. Pitfall: the index must be abstract. `(type (money p) int)`, an alias whose parameter `p` is unused, makes `(money client)` and `(money db)` the same type, and nothing is checked. `lint/phantom-alias` fires on such an alias (a record, variant or gadt is fine); keep the type abstract in a `sig`, as above and in Example 6. This is the user-level pattern; the prelude's `Req.text` (03 §4.7) is the built-in case for strings.

## 12. Out of scope for v0

Full dependent types and type-level computation; quantified predicates (the bounded list quantifiers of §2.3 are sugar for measures); reflection of recursive functions into the logic and proof by logical evaluation (a `lemma`, §5, is proved by the ordinary checker, never evaluated); abstract and bounded refinements; the set, sequence, string, bitvector, nonlinear (beyond the ground instances of §2.5, and `/` or `mod` by a non-literal divisor) and float theories; `is-C` constructor tests inside a measure body, a proof-requiring `String.get!`/`String.sub!` in the prelude (use `String.get?`/`String.sub?`, or index `(Array.of_list (String.to_list s))` under its `alen`); strong updates and flow-sensitive refinements on mutable state; refinements on effects or error rows; refinements on GADT indices; measures over GADT types; refined GADT constructor arguments whose types mention type variables; any refinement relation between the sorts a GADT index equation identifies. Shipping SMT at all is itself a close call (Close tradeoff 5).

## 13. Worked examples

The examples rely on these refined prelude signatures, items of the shipped prelude `.nli` files (`list.nli`, `array.nli`, `string.nli`, `char.nli`, and for Example 8 `decimal.nli`; 03 §10, 11 §6), shown here with qualified names. `/` and `mod` are operators, not `.nli` items: their nonzero-divisor precondition is built in (§6), and the `/` line is exposition (it is also the type `/` and `mod` have as values, §6).

```
(val List.length : (-> (l : (list a)) {n : int | (= n (len l))}))
(val Array.length : (-> (a : (array e)) {n : int | (= n (alen a))}))
(val Array.get! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e))
(val Array.set! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e unit))
(val String.length : (-> (s : string) {n : int | (= n (slen s))}))
(val String.to_list : (-> (s : string) {l : (list char) | (= (len l) (slen s))}))
(val Char.code : (-> (c : char) {n : int | (and (<= 0 n) (<= n 255))}))
(val / : (-> (a : int) (d : {d : int | (<> d 0)}) int))
```

### Example 1. Safe array indexing

```
(type nat {v : int | (<= 0 v)})

(fn sum-from ((v : (array int)) (i : {i : int | (and (<= 0 i) (<= i (alen v)))})) : int
  (decreases (- (alen v) i))
  (if (= i (Array.length v))
      0
      (+ (Array.get! v i) (sum-from v (+ i 1)))))
```

In the else branch the checker knows `(<> i (alen v))` and `(<= i (alen v))`, so `(< i (alen v))` holds and `Array.get!` is safe. Since `(alen v) <= max_int`, `(+ i 1)` is exact and the recursive precondition holds. Recursion is not structural, so `(decreases ...)` is required (04 §2): `(- (alen v) i)` is non-negative and drops by one at the call.

### Example 2. Division by a nonzero divisor

```
(measure sum-of ((l : (list int))) : int
  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(type (nelist a) {l : (list a) | (> (len l) 0)})

(fn mean ((xs : (nelist int))) : int
  (let ((s (sum-of xs)) (n (List.length xs)))
    (/ s n)))
```

`sum-of` is an executable measure: it runs in code and is a function symbol in proofs. The VC is `(> (len xs) 0) ∧ (= n (len xs)) ⊢ (<> n 0)`. With `(list int)` instead of the alias, the diagnostic of §10 is produced.

### Example 3. Non-empty head

```
(fn head! ((l : (nelist a))) : a
  (match l
    ((:: h _) h)
    ([] (unreachable))))
```

In the `[]` arm the hypotheses are `(= (len l) 0)` (constructor equation) and `(> (len l) 0)`. They contradict, so the precondition `false` of `unreachable` holds. Emitted OCaml: `match l with h :: _ -> h | [] -> assert false`.

### Example 4. Sorted insert

```
(measure first ((l : (list int))) : int
  (match l ([] 0) ((:: h _) h)))

(measure sorted ((l : (list int))) : bool
  (match l
    ([] true)
    ((:: h t) (and (sorted t) (or (= (len t) 0) (<= h (first t)))))))

(fn insert ((x : int) (l : {l : (list int) | (sorted l)}))
  : {v : (list int) | (and (sorted v)
                           (= (len v) (+ 1 (len l)))
                           (or (= (first v) x)
                               (and (> (len l) 0) (= (first v) (first l)))))}
  (match l
    ([] [x])
    ((:: h t)
     (if (<= x h)
         (:: x l)
         (:: h (insert x t))))))
```

`first` is meaningful only when `(> (len l) 0)`; it is 0 on `[]`. The disjunction about `first` is the inductive strengthening that makes the recursive arm go through: there `h < x`, and `h <= (first t)` when `t` is non-empty. Recursion is structural on `t`. Permutation is not provable without sets (Close tradeoff 1).

### Example 5. Result-returning parse with a length bound

```
(val max_digits : int 18)
(type digit {d : int | (and (<= 0 d) (<= d 9))})
(type parse_error (| (BadChar char) (TooLong {n : int | (> n max_digits)})))

(fn digits-of ((cs : (list char)))
  : (result {v : (list digit) | (= (len v) (len cs))} parse_error)
  (match cs
    ([] (Ok []))
    ((:: c rest)
     (let ((d (- (Char.code c) 48)))
       (if (and (<= 0 d) (<= d 9))
           (match (digits-of rest)
             ((Ok ds) (Ok (:: d ds)))
             ((Error e) (Error e)))
           (Error (BadChar c)))))))

(fn parse-digits ((s : string))
  : (result {v : (list digit) | (and (= (len v) (slen s)) (<= (len v) max_digits))}
            parse_error)
  (let ((n (String.length s)))
    (if (> n max_digits)
        (Error (TooLong n))
        (digits-of (String.to_list s)))))
```

`d` is exact because `Char.code` is in range. The element refinement `digit` flows through `::` by polymorphic instantiation. The `TooLong` payload carries its own evidence; the error type is a declared variant, not a row (§7.7).

### Example 6. State-machine handle (phantom states and a refined quota)

```
(module Conn
  (sig
    (type opened)
    (type closed)
    (type (conn s))
    (measure quota ((c : (conn opened))) : int)
    (invariant ((c : (conn opened))) (<= 0 (quota c)))
    (val connect : (-> (host : string) (q : nat) {c : (conn opened) | (= (quota c) q)}))
    (val send : (-> (c : {c : (conn opened) | (> (quota c) 0)}) (msg : string)
                    {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}))
    (val close : (-> (c : (conn opened)) (conn closed))))
  (type opened (| Opened))
  (type closed (| Closed))
  (type (conn s) (record (host : string) (left : nat)))
  (measure quota ((c : (conn s))) : int (match c ({left} left)))
  (fn connect ((host : string) (q : nat)) : {c : (conn opened) | (= (quota c) q)}
    {host host left q})
  (fn send ((c : {c : (conn opened) | (> (quota c) 0)}) (msg : string))
    : {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}
    {c with left (- (. c left) 1)})
  (fn close ((c : (conn opened))) : (conn closed)
    {host (. c host) left (. c left)}))

(open Conn)

(fn send-two ((c : {c : (conn opened) | (>= (quota c) 2)}) (a : string) (b : string))
  : (conn closed)
  (let ((c1 (send c a))
        (c2 (send c1 b)))
    (close c2)))
```

- Calling `send` on a `(conn closed)` is a unification error; no SMT is involved.
- A third `send` fails with `refine/precondition`, obligation `(> (quota c2) 0)`, counterexample `(quota c2)` = 0.
- Inside the module, the invariant follows from the field refinement `left : nat`; in `send`, `(- (. c left) 1)` is a `nat` because `(> (quota c) 0)`.

### Example 7. Money transfer with conservation

```
(val max_cents : int 1000000000000000)
(type cents {v : int | (and (<= 0 v) (<= v max_cents))})
(type account (record (id : int) (bal : cents)))
(type moved (record (from : account) (into : account)))
(type xfer_error (| (Insufficient cents cents) WouldExceedCap))

(fn transfer ((a : account) (b : account) (amt : cents))
  : (result {r : moved | (and (= (. (. r from) bal) (- (. a bal) amt))
                              (= (. (. r into) bal) (+ (. b bal) amt))
                              (= (+ (. (. r from) bal) (. (. r into) bal))
                                 (+ (. a bal) (. b bal))))}
            xfer_error)
  (if (< (. a bal) amt)
      (Error (Insufficient (. a bal) amt))
      (if (> amt (- max_cents (. b bal)))
          (Error WouldExceedCap)
          (Ok {from {a with bal (- (. a bal) amt)}
               into {b with bal (+ (. b bal) amt)}}))))
```

`max_cents` is 10^15, below `max_int`. Bounding `cents` makes every `+` and `-` here exact (§2.2). The `cents` obligations on the new balances follow from the two guards. Conservation (the third conjunct) is linear arithmetic over the record equations of §3.3.

### Example 8. A proofing schedule: a rest, the water for a dough, an oven slot and the proofer's power (Decimal)

```
(type minute {m : int | (and (<= 0 m) (<= m 10080))})

(type batch
  (record (flour : Decimal.ticks) (hydration : Decimal.bp) (hours : Decimal.micros))
  (derive show eq yojson))

(fn ready-at ((mixed : minute) (rest : minute)) : minute
  (requires (<= (+ mixed rest) 10080))
  (+ mixed rest))

(fn water-for ((flour : Decimal.ticks) (h : Decimal.bp)) : int
  (requires (and (<= 5000 h) (<= h 10000)))
  (ensures (and (<= 0 result) (<= result flour)))
  (Decimal.mul-bp-ticks flour h))

(fn oven-slot ((ready : minute) (free : minute))
  : (option {v : int | (and (<= ready v) (<= v (+ ready 45)))})
  (if (<= free ready)
      (Some ready)
      (if (<= free (+ ready 45))
          (Some free)
          None)))

(fn proofer-cost ((kwh : Decimal.micros) (tariff : Decimal.ticks)) : Decimal.cents
  (Decimal.notional kwh tariff))
```

`Decimal.cents`, `pnl`, `ticks`, `micros` and `bp` are refined aliases of `int` in the prelude file `decimal.nli` (money and quantities as fixed-scale integers: `ticks` has four fraction digits, `micros` six, `bp` is basis points). Their bounds put every `+` and `-` of such values in range (§2.2), and `Decimal.mul-bp-ticks` and `Decimal.notional` are trusted items whose result refinements state ⌊p·b/10^4⌋ and ⌊q·p/10^8⌋ together with the bounds the product instances of §2.5 cannot derive (`|r| ≤ 100·p`, `r ≥ 0` for `b ≥ 0`, and so on). `minute` is a local refined alias (the minutes of one week, 0 to 10080). `batch` shows the three Decimal scales as record fields with derived printers and codecs; no function of the example uses it. The bounds of two minutes keep their `+` in range, but not inside the alias: without the `requires`, `ready-at` is **refuted** with `refine/postcondition`, `wrap_only` false and `may_be_spurious` false (`mixed` = 10080, `rest` = 1; `+` is interpreted, so the model is a genuine witness). With it the result refinement is linear and **proved**. `water-for` is the weight of water for a hydration in basis points (5000 to 10000, that is 50 to 100 per cent of the flour weight). Its `ensures` follows from two of the trusted implications of `mul-bp-ticks`, `b ≥ 0` giving `r ≥ 0` and `b ≤ 10^4` giving `r ≤ p`; the `requires` supplies both premises, and its lower bound is stronger than the proof needs. Without the `requires`, `water-for` is **refuted** with `may_be_spurious` **true**, because `mul` is uninterpreted and the model is solver-chosen (a solver may print `flour` = 2, `h` = 10001, `r` = 3, which ⌊20002/10^4⌋ = 2 rules out). The refutation itself is genuine; hand-checked witnesses are `flour` = 10000, `h` = 10001 (⌊100010000/10^4⌋ = 10001, above the flour weight) and `h` = -1 (⌊-10000/10^4⌋ = -1, below zero). `oven-slot` returns an option whose payload carries a two-sided inline dependent refinement, `ready ≤ v ≤ ready + 45` (a proofed dough waits at most 45 minutes for the oven, an example value); each `Some` is proved from the guards of its branch, and a later oven gives `None`. `proofer-cost` has no contract of its own: its result type `Decimal.cents` is an obligation on the trusted result of `notional`, whose bounds `0 ≤ r ≤ 10^15` are those of `cents`. A predicate may not call a program function (§2.3), so a limit on such a cost is not a `requires` on `(Decimal.notional q p)`: it is a runtime guard on the bound result whose branch proves the payload of an option. Hand count of the discharged obligations in the four functions: 9 (`ready-at`: the result; `water-for`: two arguments and the `ensures`; `oven-slot`: the two payloads; `proofer-cost`: two arguments and the result); the refined `.nli` items the functions use are counted in `trust.nli_refined`.

**Under `--target melange`** (03 §4.11) a refined `int` is `in_range` 32-bit, so the aliases are effectively bounded by -2^31..2^31-1 whatever their written bounds (`cents` about 21.47 million, `micros` about 2147), and the bound facts above that make `+` and `-` of such values provably in range do not hold there: `cents + cents` can exceed 2^31-1, so a Decimal program proved natively may get `wrap_only` refutations under `--target melange` (the module is re-proved under the melange target, 11 §5). The trusted results of `mul-bp`, `mul-bp-ticks` and `notional` are not available there (`(target ocaml)`); `mul-div-floor` returns `None` past 32 bits. The program is then to be written against `mul-div-floor`'s option or bounded by a `requires`.

## 14. Close tradeoffs

1. **Sets excluded from v0.** With finite sets (`elems`) the checker could prove that sorted insert is a permutation; without them only sortedness and length.
2. **Guarded overflow encoding.** Sound and silent for code that never mentions bounds, but facts about unbounded arithmetic are simply lost (the guard is unprovable) instead of reported as overflow. The alternative, an obligation per operation, is more explicit and much noisier.
3. **No refinement inference for `letrec`.** Liquid inference often finds such invariants, but when it fails it silently infers a weak one and the error points far from the cause. v0 requires annotations.
4. **Explicit `(unreachable)` arms.** The checker could accept omitted arms once it proves them dead. Writing them costs a line but keeps exhaustiveness purely syntactic (04 §1) and makes intent visible to a reviewer.
5. **Shipping SMT in v0 at all.** The alternative is property tests only. SMT ships because the fragment is narrow enough to stay fast.

## 15. Error codes introduced or used by this file

Each code is in the catalogue of 10 §4, with its shape, together with `refine/solver-missing` and `refine/solver-version` (§9).

| Code | Severity | Meaning | Fix shape |
|---|---|---|---|
| `refine/precondition` | error | argument, `requires`, or operator precondition (`/`, `mod`, `Array.get!`, `!` functions) not met at a call site | guard or strengthen caller (m) |
| `refine/postcondition` | error | body does not establish the declared result refinement or `ensures` | weaken postcondition / add assert step (h) |
| `refine/violated` | error | any other subtyping obligation (refined constructor argument or field, refined mutable write, sig ascription, `invariant`) | guard or strengthen (m) |
| `refine/unreachable` | error | `(unreachable)` not proven dead | add precondition or handle the arm (h) |
| `refine/decreases` | error | the measure is not shown non-negative at a recursive call, or not shown to decrease there (04 §2) | adjust measure or add `requires` (h) |
| `refine/timeout` | error | `rlimit` exhausted; carries the budget and split points | add assert step; `raise_budget` last (h) |
| `refine/unproven` | error | `unknown` verdict without an exhausted budget | add assert step (h) |
| `refine/bad-pred` | error | predicate outside §2.3: program-function call, float, non-literal divisor, quantifier (other than the bounded list quantifiers), mutable field, unbound binder, a recursive `pred` (`predicate `p` is recursive through `q``), a nested quantifier ("nested quantifiers are not supported in v0; declare a measure for the inner one"), a quantifier body mentioning its list ("the body of `forall` may not mention the list `l` itself; bind what you need to a parameter"), a quantifier binder of another type than the list's elements ("the binder of `forall` is `(x : string)` but `l` is a `(list int)`") | rewrite with measures (h) |
| `refine/bad-measure` | error | measure violates a §3 condition, including the parametric-measure messages "a measure's first parameter must be a variant, record or list", "extra measure parameter `k` must be `int`, `bool` or a declared type" and "recursive application of `m` must pass its extra parameters unchanged" | restructure as a single structural match (h) |
| `refine/assume-denied` | error | `assume` under `--deny-assume` | replace with `assert` or a proof (h) |
| `refine/lemma-in-value` | error | a lemma called outside a statement position or used as a value (§5): "lemma `name` can only be called as a statement; its result is a proof, not a value" | call it as a non-last `do` element (h) |
| `refine/lemma-arg` | error | a lemma argument that is not a binder, literal or immutable field chain: "a lemma argument must be a binder, a literal or an immutable field read; bind `e` with `let` first" | bind it with `let` (h) |
| `total/lemma-partial` | error | a lemma that is `(partial ..)`, or reaches (transitively) a partial function or a `(todo ..)`, or calls a function value of unknown totality: "a lemma must be total[: …]" | prove it by structural recursion or `(decreases e)` (h) |
| `total/lemma-impure` | error | a lemma with a capability or mutable parameter, or reaching (transitively) a write, a global mutable read, an ambient-IO value or `parallel`: "a lemma must be pure[: …]" | state the fact about values (h) |
| `refine/unsupported` | error | a signature invariant's type occurs in a sig val where no proof reaches (§7.5, spec gap 2); a functor argument of unknown signature for a refined parameter (gap 2) | change the val's type or drop the invariant (h) |
| `refine/runtime-check-skipped` | warning | `--runtime-checks` cannot execute a predicate over an abstract measure | none (h) |

The lints of 10 §4 (`lint/bool-pair`, `lint/unrefined-int`, `--strict` only) are not refinement codes; `lint/unrefined-int` points here (§2.2) for why an unbounded `int` makes `+` and `*` proofs fail.

Diagnostic extensions used here, part of 10 §1 (and the summary `trust` object, part of 10 §2): `obligation.origin`, `obligation.rlimit`, `env[].refinement`, `env[].source`, `counterexample.may_be_spurious`, `fixes[].kind`. Also: `obligation.wrap_only`, `obligation.mul_instances`, `obligation.measure_instances`, `obligation.defs` and the fix kinds `bound_result`, `bound_length`, `bound_operand` (§10).

## Spec gaps

The points below settle how this file meets 02 and 03, numbered for reference.

1. 02 §4 defines n-ary `and`/`or` and binary `=>`/`<=>`, the connectives of §2.3.
2. 02 §3.1 `sigitem` has bodiless `(measure name ((x : T)) : S)` and `(invariant ((x : T)) p)`, both used in §7.5 and Example 6.
   Checking rule: a module or functor body is checked against its signature, and a functor argument against the parameter's signature, one `val` at a time. The rule is refined subtyping (§7.4), and every failure is `refine/violated`. Parameters are named as the definition names them, and named-argument dependencies are substituted on both sides. The signature's parameter refinements, its `requires` and the module's invariants are hypotheses, and the definition's parameter refinements and `requires` are goals (contravariant). The definition's result refinement and `ensures` are hypotheses, and the signature's are goals (covariant). Refinements nested inside the types are compared the same way, using the variance of §7.6. The origins are "signature of `M.f`" and "argument `A` of functor `F`". Clients call through the signature's type only. A functor body assumes its parameter's refined vals. Clients of `(module N (F A))` see F's result signature. The argument A is seen as the functor sees it: a module through its signature (else its body), a functor application through its functor's result signature (else that functor's body), and a parameter of an enclosing functor through the parameter's signature. An argument whose signature cannot be determined is the error `refine/unsupported` on the application when the parameter's signature carries a refinement, never a silent acceptance.
   Invariants: an invariant `(invariant ((x : T)) p)` acts as a refinement conjoined onto T, wherever T occurs in a shown val's type. Through covariant positions (option, list, tuple, result, iarray and covariant user types), it is proved deeply: inside the module, at the result of every fn and val the signature shows, and at every argument of a call, from inside the module, to a fn the signature shows. The origin is "invariant on `T`". It is assumed the same deep way for the parameters of shown fns, and for every binder of type T outside the module. Where T occurs in a shown val's type at a position no proof reaches, the checker reports the error `refine/unsupported` on the sig val, never a silent assumption. Those positions are: under an arrow, through an alias, under a parameter that is not covariant (`ref`, `array`, a mutable field, an abstract or invariant user type), or a polymorphic instance of T's type constructor such as `(conn s)`.
   Names: the refinement checker never re-resolves a name. The type checker records, for every program name and every identifier of a written predicate, the top-level item it denotes. Resolution is positional, opens included. The checker reads that record.
   Not covered in v0: invariants whose binder type has type variables (a polymorphic instance is `refine/unsupported`, above); measures and invariants declared in a functor parameter's signature; functors with more than one parameter (a definition type-checks and emits, but any application of one is `type/arity`, so none is ever checked against its parameters). A refined file-level `sig` (the file's first form) is checked against its own file per val like a module's (origin "signature of `f`"). A file's refined `.nli` interface used by another file is gap 6.
3. A logic constant has no form of its own: it is a top-level `(val name : int n)` whose expression is an integer literal (§2.4; Example 5's `max_digits`, Example 7's `max_cents`). In a runtime check the constant is referenced by name, never inlined, so OCaml's scoping of `(open M)` matches the checker's (§8 item 3).
4. Totality is the default and has no attribute (03 §2.2, 04); this file uses only `(partial ..)` and `(decreases ..)`.
5. 03 §7 names `Array.get!`/`get?`/`set!`/`set?` and `Iarray.get!`/`get?`; `alen` is the length measure for both.
6. The refined prelude signatures of §13 are items of the prelude `.nli` files (03 §10), whose grammar admits refined types and named arguments (11 §6); `String.to_list` is the shim `Nl_rt.String.to_list`. They are trusted (§4.1 item 4) and counted in `trust.nli_refined`. `/` and `mod` stay built-in operators with the nonzero-divisor precondition of §6; operators are not declared in `.nli` files. The refinements of a user `.nli` imported with `(require ..)` are used and trusted the same way; a malformed predicate in an imported item is `refine/bad-pred` at its `.nli` span even when the item is unused. That load-time validation covers top-level refined vals in the root scope only, and the shipped prelude `.nli` files are not re-validated on each check (they are exercised by the test suite). Calls of a refined `.nli` item are runtime-checked under `--runtime-checks` whether qualified or reached through `(open M)`; of the prelude's own items only the bounds of `Array.get!`/`Array.set!` are (11 §6).
7. The summary-line `trust` object (§8 item 4) is defined in 10 §2. Every summary line carries it (`nl check`, `nl type`, `nl sig`, `nl emit`, and an `nl audit` that fails); `nli_refined` counts the distinct refined `.nli` items, prelude included, a file uses; a file that stops before it types contributes 0.
8. 02 §3.4 record patterns bind field names, and a record pattern MAY list a subset of the fields, as Example 6's `{left}` does (`examples/refine-6.nl`).
