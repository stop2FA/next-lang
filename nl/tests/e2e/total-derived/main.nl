(type (tree a) (| Leaf (Node (list (tree a)) a)) (derive show eq compare hash yojson sexp gen))

(type node (record (v : int) (kids : (list node))) (derive show eq compare hash yojson sexp))

(type e (| (Lit int) (R r)) (derive show eq compare hash yojson sexp)
  (and r (record (body : e)) (derive show eq compare hash yojson sexp)))

(type nest (| NL (NN (list (list nest))) (NA (array (option nest))) (NAA (array (array nest))) (NR (result nest nest)))
  (derive show eq compare hash yojson sexp gen))

(fn b ((x : bool)) : string (Bool.to-string x))

(fn cat3 ((x : string) (y : string) (z : string)) : string (^ x (^ y z)))

(fn rt-node ((n : node)) : string
  (cat3 (match (node-of-yojson (node-to-yojson n)) ((Ok q) (b (equal-node n q))) ((Error (Json_error m)) m))
     " "
     (match (node-of-sexp (node-to-sexp n)) ((Ok q) (b (equal-node n q))) ((Error (Sexp_error m)) m))))

(fn rt-e ((x : e)) : string
  (cat3 (match (e-of-yojson (e-to-yojson x)) ((Ok q) (b (equal-e x q))) ((Error (Json_error m)) m))
     " "
     (match (e-of-sexp (e-to-sexp x)) ((Ok q) (b (equal-e x q))) ((Error (Sexp_error m)) m))))

(fn rt-nest ((x : nest)) : string
  (cat3 (match (nest-of-yojson (nest-to-yojson x)) ((Ok q) (b (equal-nest x q))) ((Error (Json_error m)) m))
     " "
     (match (nest-of-sexp (nest-to-sexp x)) ((Ok q) (b (= (compare-nest x q) 0))) ((Error (Sexp_error m)) m))))

(fn main ((env : Eio.env)) : unit
  (let ((out (Eio.Stdenv.stdout env))
        (n {v 1 kids [{v 2 kids []} {v 3 kids [{v 4 kids []}]}]})
        (x (R {body (R {body (Lit 7)})}))
        (y (NN [[NL (NR (Ok NL))] [] [(NA (Array.of_list [None (Some (NAA (Array.of_list [(Array.of_list [NL])])))])) (NR (Error NL))]])))
    (do
      (Eio.Flow.copy_string (^ (show-tree Format.pp-int (Node [Leaf (Node [Leaf] 2)] 1)) "\n") out)
      (Eio.Flow.copy_string (cat3 (show-node n) "\n" (^ (rt-node n) "\n")) out)
      (Eio.Flow.copy_string (cat3 (show-e x) "\n" (^ (rt-e x) "\n")) out)
      (Eio.Flow.copy_string (cat3 (show-nest y) "\n" (^ (rt-nest y) "\n")) out))))
