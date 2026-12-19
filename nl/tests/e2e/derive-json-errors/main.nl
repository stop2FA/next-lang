(type point (record (x : int) (y : int)) (derive yojson))

(type shape (| (Circle float) (Rect float float) Empty) (derive yojson))

(fn parse ((s : string)) : Yojson.Safe.t
  (match (Yojson.Safe.from-string s)
    ((Ok j) j)
    ((Error _) (Yojson.Safe.make Yojson.Safe.Null))))

(fn point-line ((s : string)) : string
  (match (point-of-yojson (parse s))
    ((Ok p) (^ "Ok " (Int.to_string (+ (. p x) (. p y)))))
    ((Error (Json_error m)) (^ "Error: " m))))

(fn shape-line ((s : string)) : string
  (match (shape-of-yojson (parse s))
    ((Ok _) "Ok")
    ((Error (Json_error m)) (^ "Error: " m))))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n"
         [(point-line "{\"x\":\"a\",\"y\":2}")
          (point-line "{\"x\":1}")
          (point-line "{\"x\":1,\"y\":2,\"extra\":true}")
          (point-line "[1]")
          (shape-line "[\"Square\"]")
          (shape-line "[\"Circle\"]")
          (shape-line "[\"Circle\",1.5,2.5]")
          (shape-line "[\"Circle\",1]")
          (shape-line "[\"Circle\",\"x\"]")
          (shape-line "[\"Empty\"]")
          (shape-line "[]")
          (shape-line "3")])
       "\n")
    (Eio.Stdenv.stdout env)))
