(fn square ((x : int)) : int (* x x))

(fn squares () : string
  (String.concat "," (List.map Int.to_string (List.map square [1 2 3 4]))))
