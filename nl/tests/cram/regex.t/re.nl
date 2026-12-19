(val digit-runs : Regex.t (Regex.of-text "\\d+"))
(fn digits ((s : string)) : (list string) (List.map (lambda ((m : Regex.match)) (Regex.matched m)) (Regex.find-all digit-runs s)))
(example (= (digits "a1 22 b333") ["1" "22" "333"]))
