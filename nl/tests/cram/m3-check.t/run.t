`(open M)` is a hoisting barrier for fn groups (03 §2.1): a fn is not hoisted above an `(open)`
that follows its caller, so the callee would not see the opened names.

  $ nl check --format text open-barrier.nl
  open-barrier.nl:2:31 error type/unbound: `late` is declared after an (open) that follows this use; move the open above `use` or define `late` before it
    fix: move the (open) above use, or define late before it
  1 errors, 0 warnings
  [1]

A macro exported from `M` may use a value `M`'s signature hides (08 §2.3): it resolves in `M`
by binding identity, is emitted `M.helper`, and `M`'s signature declares it with a
`(* macro-internal *)` comment (11 addenda).

  $ nl check --format text macro-internal.nl
  0 errors, 0 warnings
  $ nl emit --format text macro-internal.nl
  module M : sig
    val n : int
    val helper : int -> int (* macro-internal *)
  end = struct
    let helper (x : int) : int = 2 * x
    let n : int = 1
  end
  
  let main (env : Eio_unix.Stdenv.base) : unit =
    let helper = 0 in
    let t1 = Int.to_string (helper + M.helper (M.helper 3)) ^ "\n" in
    let t2 = Nl_rt_eio.stdout env in
    Nl_rt_eio.copy_string t1 t2

A module's own name is not bound inside its body (03 §4.5): `M.f` there is rejected at check
time, since OCaml binds `M` only after the struct closes.

  $ nl check --format text self-qualified.nl
  self-qualified.nl:3:28 error type/unbound: `M` is not in scope inside its own body; write `f`
    fix: write f
  1 errors, 0 warnings
  [1]

A file whose module name equals an OCaml Stdlib or runtime module (`list.nl` is `List`) is
rejected: linked with other files it would shadow that module (11 §5).

  $ nl check --format text list.nl
  list.nl:1:1 error emit/module-name-reserved: module name `List` collides with an OCaml library module; rename the file
    fix: rename the file
  1 errors, 0 warnings (trust: 1 nli_refined)
  [1]
