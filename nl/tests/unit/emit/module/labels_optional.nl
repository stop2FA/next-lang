(sig M
  (type handler (record (register : (-> (~name : string) string))))
  (type recipe (| (Simple (-> (~location : string) string))))
  (type render (-> (?pad : char) int string string))
  (val run-handler : (-> handler string))
  (val mk-recipe : (-> string recipe))
  (val drain : (-> (?acc : (list int)) (list int) (list int)))
  (val f : (-> (~a : int) (?b : int) (?c : int) unit int))
  (val joinStrings : (-> (?joiner : string) (list string) string))
  (val respond : (-> (~request : string) (?headers : (list string)) (~status : int) (~body : string) unit string))
  (val joined : (-> (list (list string)) (list string)))
  (val calls : (-> int int))
  (val partial : (-> (~x : int) int int))
  (val use-partial : (-> int (-> (~x : int) int)))
  (val apply-k : (-> (-> (~x : int) (?o : int) unit int) int))
  (val first-k : (-> (list (-> (?o : int) unit int)) int))
  (val nested : (-> (~f : (-> (~name : string) string)) string)))

(fn f ((~a : int) (?b : int) (?c : int = 3) ()) : int
  (+ a (+ c (match b ((Some v) v) (None 0)))))

(fn joinStrings ((?joiner : string = "") (xs : (list string))) : string (String.concat joiner xs))

(fn respond ((~request : string) (?headers : (list string)) (~status : int) (~body : string) ()) : string
  (String.concat " " [request (Int.to_string status) body (match headers ((Some hs) (String.concat "," hs)) (None "-"))]))

(fn joined ((rows : (list (list string)))) : (list string) (List.map (joinStrings ~joiner:",") rows))

(fn calls ((n : int)) : int
  (let ((o (Some 7)))
    (+ (+ n (f ~a:1 ()))
       (+ (f ~a:1 ~b:2 ())
          (+ (f ~a:1 ?b:o ())
             (+ (f () ~a:2)
                (String.length (respond ~request:"r" ~status:200 ~body:"b" ()))))))))

(fn partial ((~x : int) (y : int)) : int (+ x y))

(fn use-partial ((n : int)) : (-> (~x : int) int) (partial n))

(fn apply-k ((k : (-> (~x : int) (?o : int) unit int))) : int (k ~x:1 ()))

(fn nested ((~f : (-> (~name : string) string))) : string (f ~name:"n"))

(fn first-k ((xs : (list (-> (?o : int) unit int)))) : int
  ((lambda ((ys : (list (-> (?o : int) unit int)))) (match ys ([] 0) ((:: k _) (k ())))) xs))

(type handler (record (register : (-> (~name : string) string))))
(type recipe (| (Simple (-> (~location : string) string))))
(type render (-> (?pad : char) int string string))

(fn run-handler ((h : handler)) : string ((. h register) ~name:"x"))

(fn mk-recipe ((s : string)) : recipe (Simple (lambda ((~location : string)) (String.concat "" [s location]))))

(fn drain ((?acc : (list int) = []) (xs : (list int))) : (list int)
  (decreases xs)
  (match xs ([] (List.rev acc)) ((:: x rest) (drain ~acc:(:: x acc) rest))))

(test "calls" (= (calls 0) 31))
