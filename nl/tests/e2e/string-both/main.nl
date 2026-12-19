(fn show-opt ((o : (option int))) : string (match o ((Some n) (^ "Some " (Int.to_string n))) (None "None")))

(fn show-list ((l : (list string))) : string
  (^ "[" (^ (String.concat "|" (List.map (lambda ((s : string)) (^ "<" (^ s ">"))) l)) "]")))

(fn find-line ((s : string) (needle : string)) : string
  (String.concat "" ["find? \"" s "\" \"" needle "\" " (show-opt (String.find? s needle))]))

(fn replace-line ((s : string) (needle : string) (by : string)) : string
  (String.concat "" ["replace_all \"" s "\" \"" needle "\" \"" by "\" \"" (String.replace_all s needle by) "\""]))

(fn split-line ((sep : string) (s : string)) : string
  (String.concat "" ["split_on \"" sep "\" \"" s "\" " (show-list (String.split_on sep s))]))

(fn lines ((_ : unit)) : (list string)
  [(find-line "hello" "ll")
   (find-line "abc" "")
   (find-line "" "")
   (find-line "ab" "abc")
   (find-line "abc" "bc")
   (find-line "abab" "ab")
   (find-line "a-b-c" "x")
   (replace-line "a.b.c" "." "-")
   (replace-line "abc" "" "x")
   (replace-line "aaa" "aa" "b")
   (replace-line "aa" "a" "aa")
   (replace-line "path/to/file" "/" "::")
   (replace-line "xab" "ab" "")
   (split-line "," "a,,b")
   (split-line "" "abc")
   (split-line "," "")
   (split-line "::" "a::b::")
   (split-line "aa" "aaa")
   (^ "pipeline " (String.concat "+" (String.split_on ";" (String.replace_all "k=1; k=2; k=3" " " ""))))])

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (String.concat "\n" (lines ())) "\n") (Eio.Stdenv.stdout env)))
