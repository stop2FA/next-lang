An nl abort (11 §3) writes `nl: ...` to stderr and exits 2: the emitted program below asks Path.load-max to
read a directory, a failure Eio reports and the runtime turns into an abort.

  $ nl emit --format text --out p abort.nl
  $ (cd p && dune build --root . 2>&1)
  $ ./p/_build/default/bin/main.exe
  nl: load-max: Eio.Io Unix_error (Is a directory, "readv", "")
  [2]
