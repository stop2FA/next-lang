(val pair : Regex.t (Regex.of-text "(\\w+)=(\\d+)?"))

(val word : Regex.t (Regex.of-text "[a-z]+"))

(val sep : Regex.t (Regex.of-text "[ ,]+"))

(val shout : Regex.t (Regex.of-text-with [Regex.Caseless] "^hello\\b"))

(fn show-opt ((o : (option string))) : string (match o ((Some s) (^ "\"" (^ s "\""))) (None "None")))

(fn show-span ((m : Regex.match)) : string
  (match (Regex.span m) ((tuple a b) (^ (Int.to_string a) (^ ".." (Int.to_string b))))))

(fn pair-line ((m : Regex.match)) : string
  (String.concat " " ["pair" (Regex.matched m) (show-opt (Regex.group? m 1)) (show-opt (Regex.group? m 2)) (show-span m)]))

(fn show-piece ((p : Regex.piece)) : string
  (match p ((Regex.Text t) (^ "T(" (^ t ")"))) ((Regex.Delim d) (^ "D(" (^ (Regex.matched d) ")")))))

(fn tag ((names : (list string))) : Regex.t
  (Regex.seq [(Regex.lit "<") (Regex.group (Regex.alt (List.map Regex.lit names))) Regex.anything (Regex.lit ">")]))

(fn tag-line ((r : Regex.t) (s : string)) : string
  (match (Regex.find? r s)
    ((Some m) (String.concat " " ["tag" s (show-opt (Regex.group? m 1))]))
    (None (String.concat " " ["tag" s "no"]))))

(fn first-len ((r : Regex.t) (s : string)) : string
  (match (Regex.find? r s) ((Some m) (Int.to_string (String.length (Regex.matched m)))) (None "no")))

(fn first-group ((r : Regex.t) (s : string) (i : int)) : string
  (match (Regex.find? r s) ((Some m) (show-opt (Regex.group? m i))) (None "no")))

(fn lines ((_ : unit)) : (list string)
  (let ((text "a=1, bb=22, c=, d=x, e=5")
        (pairs (Regex.find-all pair text))
        (t (tag ["p" "div" "a.b"])))
    (List.concat
      [[(^ "pairs " (Int.to_string (List.length pairs)))]
       (List.map pair-line pairs)
       [(^ "replace " (Regex.replace word (lambda ((m : Regex.match)) (^ "[" (^ (String.uppercase_ascii (Regex.matched m)) "]"))) "ab 12 cd"))
        (^ "replace-first " (Regex.replace-first word (lambda ((m : Regex.match)) (String.uppercase_ascii (Regex.matched m))) "ab cd"))
        (^ "replace-text " (Regex.replace-text word "$1" "ab-cd"))
        (^ "split " (String.concat "|" (Regex.split sep " a, b,,c ")))
        (^ "split-middle " (String.concat "|" (Regex.split (Regex.of-text ",") "a,,b")))
        (^ "split-full " (String.concat " " (List.map show-piece (Regex.split-full sep "a, b c"))))
        (tag-line t "<div class=x>")
        (tag-line t "<a.b>")
        (tag-line t "<ab>")
        (tag-line t "<span>")
        (^ "caseless " (if (Regex.matches? shout "HeLLo world") "yes" "no"))
        (^ "caseless-word " (if (Regex.matches? shout "helloworld") "yes" "no"))
        (^ "empty-matches " (Int.to_string (List.length (Regex.find-all (Regex.of-text "x*") "ab"))))
        (^ "bytes " (if (Regex.matches? (Regex.of-text "^..$") "é") "two" "one"))
        (^ "latin1 " (first-len (Regex.of-text "\\w+") "é"))
        (^ "last-iteration " (first-group (Regex.of-text "(a|b)+") "ab" 1))
        (^ "named " (first-group (Regex.of-text "(?<key>[a-z]+)=") "k=1" 1))]])))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (String.concat "\n" (lines ())) "\n") (Eio.Stdenv.stdout env)))
