(import Io (ocaml "io.nli"))

(fn line ((s : string)) : string
  (match (Io.to-int s)
    ((Ok n) (String.concat "" ["to-int " s ": Ok " (Int.to_string n)]))
    ((Error (Failure _)) (String.concat "" ["to-int " s ": Error"]))))

(fn main ((env : Ui.env)) : unit
  (let ((_ env)) (Io.print (String.concat "\n" [(line "42") (line "x")]))))
