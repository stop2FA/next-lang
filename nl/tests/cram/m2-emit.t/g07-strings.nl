(fn greet ((name : string)) : string
  (^ "hello, " (^ name "!")))

(fn size ((s : string)) : int (String.length s))
