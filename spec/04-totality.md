# 04. Totality

"Proofs over tests" requires that types mean what they say. A function of type `(-> int int)` that loops forever or crashes proves nothing. nl therefore checks two properties on every function: **exhaustiveness** (no missing cases) and **termination** (every call returns), with an explicit, visible escape hatch.

## 1. Exhaustiveness

- Every `match` MUST cover every value of the scrutinee type. The checker uses the standard ML algorithm (Maranget) extended with error rows (03 §6) and GADT index refinement.
- **GADT index refinement (03 §4.4).** On a column of GADT type the constructor set is the constructors that are possible at the column's type: each constructor's result type, instantiated on fresh variables, is refined against the column type under the equations in force; a constructor whose refinement is impossible is not part of the space, and one whose refinement cannot be decided (an index that is not locally abstract) is kept. Specialising the matrix on a GADT constructor continues with the equations that constructor adds, so later and nested columns are judged under the path's equations: a match on `(expr int)` needs no `Bool` or `Eq` arm, `(match v ((Cons x _) x))` on `(vec (s n) a)` is exhaustive, and `(tuple Nil (Cons ..))` is not a missing case of `zip` because `n = z` makes `Cons` impossible. A match nested in an arm is judged under that arm's equations, also when its check is deferred until the definition's rows are closed. Missing cases name only possible constructors, and the machine fix inserts only those.
- An arm whose pattern is impossible at the scrutinee's index is `total/redundant-arm` ("arm 2 is impossible: `Bool` builds (expr bool), not (expr int)"), with a fix deleting it; it is left out of the coverage matrix. An impossible alternative of an or-pattern is a hint-fix `total/redundant-arm` ("alternative K of arm N is impossible").
- A `_` arm on a column whose GADT space is empty (every constructor impossible) is not redundant: it is the only way to write a match on an uninhabited index, `(fn absurd ((v : (vec int a))) : int (match v (_ 0)))`.
- Missing cases are reported as concrete patterns in `missing` (10) with a machine-applicable fix that inserts arms whose bodies are `(todo "...")`.
- Redundant arms are errors (`total/redundant-arm`), not warnings. Rationale: a redundant arm in agent-written code is almost always a logic error.
- Guards `(when c)` do not count toward coverage; a guarded arm is treated as possibly failing.
- `let` with a refutable pattern is an error; use `match`.

## 2. Termination

Every `fn` and `letrec` function MUST be shown terminating by one of:

1. **Structural recursion** (default, no annotation). Each recursive call in the body has, in some fixed argument position, an argument that is a strict syntactic sub-term of the corresponding parameter (obtained through `match` patterns, nested arbitrarily, or through `(. r f)` on a record parameter). Mutual recursion is checked by the same rule across the group with a lexicographic combination chosen automatically. This covers the vast majority of functional code (folds, tree walks, interpreters over ADTs). A `letrec` function has no attributes: it must be structurally recursive, or be lifted to a top-level `fn` to use `(decreases e)` or `(partial "reason")`.

   **Algorithm.** The check is size-change termination (Lee, Jones and Ben-Amram) over the sub-term relation. Each recursive call becomes a graph from the caller's parameters to the callee's: an arc `i → j` when argument `j` is related to parameter `i`, strict when it is a strict sub-term, non-strict when it is the parameter itself. The graphs are closed under composition. The group is accepted when every idempotent graph from a function to itself has a strict arc `i → i`. Lexicographic and permuted orders are therefore found without annotations. The closure is bounded at 10,000 graphs; beyond that the diagnostic reads "recursion pattern too complex for the structural check". The groups are the strongly connected components of the fn call graph inside one module scope.

   The sub-term relation is built as follows.
   - **Parameters and shapes.** A fn parameter is related to itself (equal). The scrutinee of a `match` is read as a shape. A shape is a related variable, an immutable field access `(. x f)` of a related variable (strictly smaller than `x`'s parameter), or a `(tuple s1 … sn)` of shapes. A tuple shape is matched component-wise against a `tuple` pattern.
   - **Patterns.** A top-level pattern variable and an `(as p x)` alias take the scrutinee's relation. Every variable strictly inside a constructor, record, list, cons or tuple sub-pattern is strictly smaller. With `(or p q)` a variable keeps its relation only if every alternative gives the same one. Literals and `_` bind nothing.
   - **`let`.** A `let` (or `let?`) whose binder is a pattern is a one-clause `match` on its initialiser. A `let` variable aliases its initialiser's relation. Shadowing removes a relation.
   - **Beta rule.** An immediately applied `lambda` binds its parameters at its arguments' relations.
   - **Mutable fields.** A `mutable` field gives no relation, either by field access or through a record pattern, because assignment can build a cycle.
   - **Iterators.** A call of an iterator from the table below, whose fn argument either is a `lambda` with exactly as many parameters as the iterator passes or is a group member applied to all but that many arguments, is a call of that function. In that call the element parameter is strictly smaller than the collection argument's parameter; the other missing parameters (e.g. a fold accumulator) are unknown.
   - **Converters.** The result of a size-preserving converter has its argument's relation.
   - **Destructors.** A `match` on `(d x)` for a destructor `d` is a `match` on `x`.

   The tables are normative. Each entry names a prelude item. The `Array.*` and `Seq.*` entries assume acyclic data: termination through mutable data is out of scope.

   Iterators (argument positions are 0-based; the element parameter is counted from the end of the fn argument's parameters):

   | Function | Fn argument | Element parameter ← collection argument |
   |---|---|---|
   | `List.map` | 0 | last ← 1 |
   | `List.iter` | 0 | last ← 1 |
   | `List.filter` | 0 | last ← 1 |
   | `List.filter_map` | 0 | last ← 1 |
   | `List.concat_map` | 0 | last ← 1 |
   | `List.exists` | 0 | last ← 1 |
   | `List.for_all` | 0 | last ← 1 |
   | `List.find?` | 0 | last ← 1 |
   | `List.partition` | 0 | last ← 1 |
   | `List.mapi` | 0 | last ← 1 |
   | `List.iteri` | 0 | last ← 1 |
   | `List.fold_left` | 0 | last ← 2 |
   | `List.fold_right` | 0 | second-to-last ← 1 |
   | `Option.map` | 0 | last ← 1 |
   | `Option.bind` | 1 | last ← 0 |
   | `Option.iter` | 0 | last ← 1 |
   | `Result.map` | 0 | last ← 1 |
   | `Result.bind` | 1 | last ← 0 |
   | `Array.map` | 0 | last ← 1 |
   | `Array.iter` | 0 | last ← 1 |
   | `Array.fold_left` | 0 | last ← 2 |
   | `Seq.map` | 0 | last ← 1 |
   | `Format.pp-list` | 0 | last ← 2 |
   | `Format.pp-array` | 0 | last ← 2 |
   | `Format.pp-option` | 0 | last ← 2 |
   | `Format.pp-result` | 0 | last ← 3 |
   | `Format.pp-result` | 1 | last ← 3 |
   | `List.equal` | 0 | second-to-last ← 1, last ← 2 |
   | `List.compare` | 0 | second-to-last ← 1, last ← 2 |
   | `Option.equal` | 0 | second-to-last ← 1, last ← 2 |
   | `Option.compare` | 0 | second-to-last ← 1, last ← 2 |
   | `Result.equal` | 0 | second-to-last ← 2, last ← 3 |
   | `Result.equal` | 1 | second-to-last ← 2, last ← 3 |
   | `Result.compare` | 0 | second-to-last ← 2, last ← 3 |
   | `Result.compare` | 1 | second-to-last ← 2, last ← 3 |

   Size-preserving converters (argument 0 is the collection; the result has its relation):

   | Function |
   |---|
   | `Array.to_list` |
   | `Array.of_list` |
   | `List.rev` |

   Destructors (a match on the result is a match on the argument):

   | Function | Viewed argument |
   |---|---|
   | `Yojson.Safe.view` | 0 |
   | `Yojson.Safe.member?` | 1 |
   | `Sexp.field?` | 1 |
   | `Req.view-json` | 0 |
   | `Req.member?` | 1 |

   - **`letrec`.** A `letrec` group is its own group on its own parameters. A call from a `letrec` body into a member of the enclosing group also needs relations for the local function's parameters to the enclosing parameters. Each local parameter gets an outer relation computed by a fixpoint over all call sites of the local function, its own internal (recursive) calls included:
     - Every parameter starts with no information.
     - An external site joins its argument's relation in the enclosing scope.
     - An internal call whose argument is related to the calling local function's parameter `j` joins `j`'s outer relation. The result is strict if either step is strict. Any other internal argument is unknown.
     - The join of two equal relations is that relation; strictly smaller joined with equal is equal; relations to different parameters join to unknown; anything joined with unknown is unknown.
     - A parameter with no sites is unknown.

     The derived decoders' `(letrec ((go (xs) …)) (go items))` therefore passes when `items` is a sub-term. A local function that grows a parameter on its own recursive calls does not.
   - **Exempt members.** A group member with `(partial …)` or `(decreases …)` is removed from the group graph. Its body is not walked for arcs, no graph starts from it, and calls into it from its mates are dropped. A cycle through an exempt member therefore disappears from this check, so rule 2 requires that a group with a `(decreases …)` member has no unmeasured member: every member declares `(decreases …)` or is `(partial …)`, else `total/no-decrease` on the member ("every member of a group with (decreases) must declare a measure"). The other members of a group with only `(partial …)` exemptions are still checked.
   - **Documented limits.**
     - A rebuilt tuple argument `(f (tuple t k))` is not a sub-term, even when its components are. Matching on a tuple of related values is fine.
     - A value rebuilt from parts, such as `(f (:: b t))`, or returned by a function is not a sub-term. Use `(as (:: b _) tl)` and recur on `tl`.
     - Recursion on integers, indices or accumulators needs `(decreases …)`.
     - Groups never span modules: a call into another module is not recursion.
2. **Explicit measure**: `(decreases e)` where `e : int` is an expression over the parameters. The checker emits two refinement obligations (06) at every recursive call, under that call's path condition: `0 <= e(args at call)` and `e(args at call) < e(params)`. There is no obligation on entry. In a group every member declares `(decreases …)` or is `(partial …)` (rule 1, "Exempt members"), and every call from a measured member to a measured member, mates included, obliges `(<= 0 e_callee(args))` and `(< e_callee(args) e_caller(params))`: the measures share one well-founded order on non-negative integers, so every cycle through the group decreases. A measured member used as a value or partially applied inside its group has calls that cannot be checked, which is `refine/decreases`. The refinement checker proves both; a failure is `refine/decreases` (06 §6, 10 §4).
3. **`(partial)`** attribute. The function is exempt. Partial functions:
   - MUST NOT be used inside `measure`, `pred` or refinement predicates (06).
   - are listed by `nl audit --partial` with location and reason string: `(partial "server loop")`.
   - taint callers only for the purpose of the audit listing, not the type system (a partial callee does not make the caller partial, because the type system cannot know; the audit report shows the transitive set).
   - cannot appear in a `requires`/`ensures` predicate or a `decreases` measure (logic must be total): `total/partial-in-logic`. Only a direct reference is found, not one through a total helper that calls a partial function.

Calls through function-typed parameters or higher-order prelude functions (`List.map`, `List.fold_left`) are terminating if their arguments are; a recursive call made through a prelude function counts only through the iterator table above. Prelude `.nli` items are OCaml signatures, not nl functions, so they are trusted rather than checked; the totality check of the prelude covers its nl-written part, which defines only macros. Calls to interop functions are assumed terminating unless the signature says `(partial)`.

Non-termination that remains possible: `(partial)` functions, interop, and IO loops (which SHOULD be written as `(partial "...")` event loops). Three language-level holes also remain, and the structural check does not close them:
- **Closures stored in refs (Landin's knot).** A lambda that calls `f` with a smaller argument and is stored in a `ref` (or a mutable field or an array) can be run later from a frame where that argument is not smaller; a knot tied through a `ref` loops even with no recursive `fn` at all.
- **Negative recursive types.** A type that occurs to the left of an arrow in its own definition, such as `(type w (| (W (-> w int))))`, lets `(app (W app))` loop with no recursion in the program.
- **Cyclic arrays.** `Array.set!` can make an array contain a value that contains the array, so a structural walk through the `Array.*` iterators recurs forever; the `Array.*` and `Seq.*` table entries assume acyclic, finite data.

## 3. Runtime failures that are not termination failures

Out-of-memory, stack overflow on deep recursion, and `(todo ...)` are process aborts (03 §6.2). Stack depth is not modelled in v0; the emitter uses OCaml 5's growable stacks (default 1 GB limit).

## 4. What "total" buys

For a function with no `(partial)` attribute, no capability parameter, and a signature without `result`:
- it returns, for every input of the declared type;
- it has no side effects beyond allocation, mutation of mutable values reachable from its arguments (a function with no `ref`/`array`/mutable-record parameters is pure) and the module-level mutable values it reaches (`ref`, `atomic`, `mutex`, `Hashtbl`, mutable fields; 07 tracks those as captures for the sendable check);
- its result depends only on its arguments.

This is what makes refinement `measure`s and `pred`s (06) sound, and what lets the sendable check (07) treat pure functions as safe to share. A value that raises is not pure and not total in this sense: a `.nli` `val` declared `(catch)`, `(catch string)` or with a typed catch row `(catch Tag…)` (11 §6) is typed with its result wrapped in `option`/`result`, and any of them together with `(pure)` is refused ("a value that raises is not pure"; `parse/bad-form` for the first two, `nli/catch-shape` for a row).

## 5. Diagnostics

| Code | Meaning | Fix |
|---|---|---|
| `total/nonexhaustive` | missing cases listed in `missing` | insert arms (machine-applicable, bodies `(todo)`) |
| `total/redundant-arm` | arm unreachable | delete (machine-applicable) |
| `total/no-decrease` | ``recursive call to `g` does not decrease: argument j `a` is parameter `p` (not smaller than `q`)``, ``argument j `a` is smaller than parameter `p` `` or ``… is not a sub-term of a parameter``; a cycle reads ``recursive cycle `f → g → f` does not decrease; …``; each clause is also a labelled secondary span; "recursion pattern too complex for the structural check" when the size-change closure exceeds its bound | add `(decreases e)` or `(partial "reason")`, or restructure; a `letrec` function is lifted to a top-level `fn` first |
| `total/partial-in-logic` | ``partial function `f` used in requires`` (or `ensures`, `decreases`), at the identifier; only direct references are found | replace or prove total |
