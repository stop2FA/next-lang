(fn length ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (length t)))))

(fn safe_div ((a : int) (b : int)) : (result int string)
  (if (= b 0) (Error "div by zero") (Ok (/ a b))))

(type tree
  (| Leaf (Node tree int tree)))

(fn insert ((x : int) (t : tree)) : tree
  (match t
    (Leaf (Node Leaf x Leaf))
    ((Node l v r) (if (< x v) (Node (insert x l) v r) (if (> x v) (Node l v (insert x r)) t)))))

(fn member ((x : int) (t : tree)) : bool
  (match t
    (Leaf false)
    ((Node l v r) (if (= x v) true (if (< x v) (member x l) (member x r))))))

(fn parse_pairs ((segs : (list string)) (acc : (list (tuple string string)))) :
  (result (list (tuple string string)) string)
  (match segs
    ([] (Ok (List.rev acc)))
    ((:: seg rest)
     (match (String.split_on_char '=' seg)
       ([k v] (parse_pairs rest (:: (tuple k v) acc)))
       (_ (Error seg))))))

(fn parse_kv ((s : string)) : (result (list (tuple string string)) string)
  (if (= (String.length s) 0) (Ok []) (parse_pairs (String.split_on_char ';' s) [])))

(fn rle ((l : (list char))) : (list (tuple char int))
  (match l
    ([] [])
    ((:: c rest)
     (match (rle rest)
       ((:: (tuple d n) others)
        (if (= c d) (:: (tuple d (+ n 1)) others) (:: (tuple c 1) (:: (tuple d n) others))))
       ([] [(tuple c 1)])))))

(type instr
  (| (Push int) Add Mul Dup Pop))

(fn step ((i : instr) (st : (list int))) : (result (list int) string)
  (match i
    ((Push n) (Ok (:: n st)))
    (Add (match st ((:: a (:: b r)) (Ok (:: (+ a b) r))) (_ (Error "underflow"))))
    (Mul (match st ((:: a (:: b r)) (Ok (:: (* a b) r))) (_ (Error "underflow"))))
    (Dup (match st ((:: a r) (Ok (:: a (:: a r)))) (_ (Error "underflow"))))
    (Pop (match st ((:: _ r) (Ok r)) (_ (Error "underflow"))))))

(fn run_from ((prog : (list instr)) (st : (list int))) : (result (list int) string)
  (match prog
    ([] (Ok st))
    ((:: i rest) (match (step i st) ((Ok st2) (run_from rest st2)) ((Error e) (Error e))))))

(fn run ((prog : (list instr))) : (result (list int) string)
  (run_from prog []))

(fn merge ((a : (list int)) (b : (list int))) : (list int)
  (match a
    ([] b)
    ((:: x xs) (match b ([] a) ((:: y ys) (if (<= x y) (:: x (merge xs b)) (:: y (merge a ys))))))))

(type account
  (record (id : string) (balance : int)))

(type txn
  (| (Deposit int) (Withdraw int)))

(fn apply_one ((a : account) (t : txn)) : (result account string)
  (match t
    ((Deposit n) (Ok {a with balance (+ (. a balance) n)}))
    ((Withdraw n)
     (if (< (- (. a balance) n) 0) (Error "overdraft") (Ok {a with balance (- (. a balance) n)})))))

(fn apply_all ((a : account) (ts : (list txn))) : (result account string)
  (match ts
    ([] (Ok a))
    ((:: t rest) (let? ((a2 (apply_one a t))) (apply_all a2 rest)))))

(fn flatten ((o : (option (result int string)))) : (result int string)
  (match o
    (None (Error "missing"))
    ((Some (Ok n)) (when (< n 0)) (Error "negative"))
    ((Some (Ok n)) (Ok n))
    ((Some (Error e)) (Error e))))

(module Nel
  (sig (type (t a))
    (val make : (-> (list a) (option (t a))))
    (val head : (-> (t a) a))
    (val to_list : (-> (t a) (list a))))
  (type (t a) (| (Nel a (list a))))
  (fn make ((l : (list a))) : (option (t a)) (match l ([] None) ((:: h tl) (Some (Nel h tl)))))
  (fn head ((n : (t a))) : a (match n ((Nel h _) h)))
  (fn to_list ((n : (t a))) : (list a) (match n ((Nel h tl) (:: h tl)))))
