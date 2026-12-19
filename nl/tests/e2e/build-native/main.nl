(fn greeting ((n : int)) : string (^ "native " (Int.to_string n)))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (String.concat "\n" [(greeting 1) (greeting 2) ""]) (Eio.Stdenv.stdout env)))
