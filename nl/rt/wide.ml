(* A count that needs more than 32 bits (microseconds since the epoch): [int]
   natively; under melange the inline table's [mel] variant of each entry makes it [Int64.t]
   (nl/lib/emit/rt_inline.ml). Every definition here is an Rt_inline entry, verbatim. *)

type t = int

let zero : t = 0

let one : t = 1

let of_int (x : int) : t = x

let to_int (x : t) : int = x

let to_int_opt (x : t) : int option = Some x

let of_string (s : string) : t = Stdlib.int_of_string s

let to_string (x : t) : string = Stdlib.string_of_int x

let to_float (x : t) : float = Stdlib.float_of_int x

let of_float_floor (x : float) : t = Stdlib.int_of_float (Stdlib.floor x)

let add (a : t) (b : t) : t = a + b

let sub (a : t) (b : t) : t = a - b

let mul (a : t) (b : t) : t = a * b

let neg (x : t) : t = -x

let abs (x : t) : t = Stdlib.abs x

let succ (x : t) : t = x + 1

let pred (x : t) : t = x - 1

let div (a : t) (b : t) : t = a / b

let rem (a : t) (b : t) : t = a mod b

let fdiv (a : t) (b : t) : t =
  let q = a / b in
  if a mod b <> 0 && (a < 0) <> (b < 0) then q - 1 else q

let fmod (a : t) (b : t) : t = a - (b * fdiv a b)

let compare (a : t) (b : t) : int = Stdlib.Int.compare a b

let equal (a : t) (b : t) : bool = Stdlib.Int.equal a b

let min (a : t) (b : t) : t = Stdlib.Int.min a b

let max (a : t) (b : t) : t = Stdlib.Int.max a b

let max_int : t = Stdlib.max_int

let min_int : t = Stdlib.min_int

let hash (x : t) : int = Stdlib.Hashtbl.hash x

let land_max_int (x : t) : t = x land Stdlib.max_int

let us_per_second = of_int 1_000_000

let us_per_minute = mul us_per_second (of_int 60)

let us_per_hour = mul us_per_minute (of_int 60)

let us_per_day = mul us_per_hour (of_int 24)
