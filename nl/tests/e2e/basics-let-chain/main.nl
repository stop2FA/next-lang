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

(fn show_list ((f : (-> a string)) (l : (list a))) : string
  (^ "[" (^ (String.concat " " (List.map f l)) "]")))

(fn show_result ((f : (-> a string)) (r : (result a string))) : string
  (match r
    ((Ok v) (^ "Ok " (f v)))
    ((Error e) (^ "Error " e))))

(fn show_ss ((p : (tuple string string))) : string
  (match p ((tuple k v) (^ "(" (^ k (^ "," (^ v ")")))))))

(fn show_ci ((p : (tuple char int))) : string
  (match p ((tuple c n) (^ "(" (^ (Char.to_string c) (^ "," (^ (Int.to_string n) ")")))))))

(fn show_bool ((b : bool)) : string
  (if b "true" "false"))

(fn show_account ((a : account)) : string
  (^ (. a id) (^ " " (Int.to_string (. a balance)))))

(fn show_nel_head ((o : (option (Nel.t int)))) : string
  (match o
    ((Some n) (Int.to_string (Nel.head n)))
    (None "none")))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n"
         [(Int.to_string (length [1 2 3]))
          (show_result Int.to_string (safe_div 7 0))
          (show_bool (member 3 (insert 3 Leaf)))
          (show_result (lambda ((l : (list (tuple string string)))) (show_list show_ss l)) (parse_kv "a=1;b=2"))
          (show_result (lambda ((l : (list (tuple string string)))) (show_list show_ss l)) (parse_kv "a=1;b"))
          (show_list show_ci (rle ['a' 'a' 'b']))
          (show_result (lambda ((l : (list int))) (show_list Int.to_string l)) (run [(Push 1) (Push 2) Add]))
          (show_result (lambda ((l : (list int))) (show_list Int.to_string l)) (run [Add]))
          (show_list Int.to_string (merge [1 3] [2]))
          (show_result show_account (apply_all {id "x" balance 10} [(Withdraw 20)]))
          (show_result Int.to_string (flatten (Some (Ok -1))))
          (show_nel_head (Nel.make [7 8]))])
       "\n")
    (Eio.Stdenv.stdout env)))
