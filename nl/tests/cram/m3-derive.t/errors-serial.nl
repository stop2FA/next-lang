(type h (record (id : int) (f : (-> int int) (opaque))) (derive yojson))

(type r (record (x : (result int (| (Bad))))) (derive sexp))
