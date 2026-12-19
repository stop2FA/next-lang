(fn length ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (length t)))))

(fn safe_div ((a : int) (b : int)) : (result int string)
  (if (= b 0)
      (Error "div by zero")
      (Ok (/ a b))))

(type tree (| Leaf (Node tree int tree)))

(fn insert ((x : int) (t : tree)) : tree
  (match t
    (Leaf (Node Leaf x Leaf))
    ((Node l v r)
      (if (< x v)
          (Node (insert x l) v r)
          (if (> x v)
              (Node l v (insert x r))
              t)))))

(fn member ((x : int) (t : tree)) : bool
  (match t
    (Leaf false)
    ((Node l v r)
      (if (= x v)
          true
          (if (< x v)
              (member x l)
              (member x r))))))

(fn parse_seg ((seg : string)) : (result (tuple string string) string)
  (match (String.split_on_char '=' seg)
    ([k v] (Ok (tuple k v)))
    (_ (Error seg))))

(fn parse_all ((segs : (list string))) : (result (list (tuple string string)) string)
  (match segs
    ([] (Ok []))
    ((:: h t)
      (let? ((p (parse_seg h))
             (rest (parse_all t)))
        (Ok (:: p rest))))))

(fn parse_kv ((s : string)) : (result (list (tuple string string)) string)
  (if (= (String.length s) 0)
      (Ok [])
      (parse_all (String.split_on_char ';' s))))

(fn rle ((l : (list char))) : (list (tuple char int))
  (match l
    ([] [])
    ((:: c rest)
      (match (rle rest)
        ([] [(tuple c 1)])
        ((:: (tuple c2 n) tl) (when (= c c2))
          (:: (tuple c (+ n 1)) tl))
        (r (:: (tuple c 1) r))))))

(type instr (| (Push int) Add Mul Dup Pop))

(fn exec ((is : (list instr)) (st : (list int))) : (result (list int) string)
  (match is
    ([] (Ok st))
    ((:: i rest)
      (match i
        ((Push n) (exec rest (:: n st)))
        (Add
          (match st
            ((:: a (:: b t)) (exec rest (:: (+ a b) t)))
            (_ (Error "underflow"))))
        (Mul
          (match st
            ((:: a (:: b t)) (exec rest (:: (* a b) t)))
            (_ (Error "underflow"))))
        (Dup
          (match st
            ((:: a t) (exec rest (:: a (:: a t))))
            (_ (Error "underflow"))))
        (Pop
          (match st
            ((:: _ t) (exec rest t))
            (_ (Error "underflow"))))))))

(fn run ((is : (list instr))) : (result (list int) string)
  (exec is []))

(fn merge ((a : (list int)) (b : (list int))) : (list int)
  (match a
    ([] b)
    ((:: x xs)
      (match b
        ([] a)
        ((:: y ys)
          (if (<= x y)
              (:: x (merge xs b))
              (:: y (merge a ys))))))))

(type account (record (id : string) (balance : int)))
(type txn (| (Deposit int) (Withdraw int)))

(fn apply_one ((a : account) (t : txn)) : (result account string)
  (match t
    ((Deposit n) (Ok {a with balance (+ (. a balance) n)}))
    ((Withdraw n)
      (if (< (- (. a balance) n) 0)
          (Error "overdraft")
          (Ok {a with balance (- (. a balance) n)})))))

(fn apply_all ((a : account) (ts : (list txn))) : (result account string)
  (match ts
    ([] (Ok a))
    ((:: t rest)
      (let? ((a2 (apply_one a t)))
        (apply_all a2 rest)))))

(fn flatten ((o : (option (result int string)))) : (result int string)
  (match o
    (None (Error "missing"))
    ((Some (Ok n)) (when (< n 0)) (Error "negative"))
    ((Some (Ok n)) (Ok n))
    ((Some (Error e)) (Error e))))

(module Nel
  (sig
    (type (t a))
    (val make : (-> (list a) (option (t a))))
    (val head : (-> (t a) a))
    (val to_list : (-> (t a) (list a))))
  (type (t a) (record (hd : a) (tl : (list a))))
  (fn make ((l : (list a))) : (option (t a))
    (match l
      ([] None)
      ((:: h rest) (Some {hd h tl rest}))))
  (fn head ((n : (t a))) : a
    (. n hd))
  (fn to_list ((n : (t a))) : (list a)
    (:: (. n hd) (. n tl))))
