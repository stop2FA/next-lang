  $ nl vocab --core | head -3
  nl in one page. S-expressions. () forms  [] lists  {} records/refinements. No comments: say it as a type, contract or test
  (fn name ((x : T) (y : U)) : R body)            top-level fn, recursive, curried
  (fn f ((n : int)) : int (decreases n) body)     recursion: structural, or decreases e [each recursive call: 0 <= e' < e], or partial "reason"
  $ nl vocab --core | diff vocab.expected -
