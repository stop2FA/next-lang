type e = Empty | TooLong | NotANumber of string | OutOfRange of int

let parse_age s =
  let n = String.length s in
  if n = 0 then Error Empty
  else if n > 3 then Error TooLong
  else if not (String.for_all (fun c -> c >= '0' && c <= '9') s) then Error (NotANumber s)
  else
    let v = int_of_string ("0u" ^ s) in
    if v > 150 then Error (OutOfRange v) else Ok v
