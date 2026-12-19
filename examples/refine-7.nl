(val max_cents : int 1000000000000000)

(type cents
  {v : int | (and (<= 0 v) (<= v max_cents))})

(type account
  (record (id : int) (bal : cents)))

(type moved
  (record (from : account) (into : account)))

(type xfer_error
  (| (Insufficient cents cents) WouldExceedCap))

(fn transfer ((a : account) (b : account) (amt : cents)) :
  (result
    {r :
      moved
      |
      (and (= (. (. r from) bal) (- (. a bal) amt))
        (= (. (. r into) bal) (+ (. b bal) amt))
        (= (+ (. (. r from) bal) (. (. r into) bal)) (+ (. a bal) (. b bal))))}
    xfer_error)
  (if (< (. a bal) amt)
    (Error (Insufficient (. a bal) amt))
    (if (> amt (- max_cents (. b bal)))
      (Error WouldExceedCap)
      (Ok {from {a with bal (- (. a bal) amt)} into {b with bal (+ (. b bal) amt)}}))))

(test "transfer moves the amount"
  (= (transfer {id 1 bal 100} {id 2 bal 5} 30) (Ok {from {id 1 bal 70} into {id 2 bal 35}})))

(test "transfer of more than the balance is Insufficient"
  (= (transfer {id 1 bal 10} {id 2 bal 0} 11) (Error (Insufficient 10 11))))

(test "transfer past the cap is WouldExceedCap"
  (= (transfer {id 1 bal 10} {id 2 bal max_cents} 1) (Error WouldExceedCap)))

(test "transfer of zero changes nothing"
  (= (transfer {id 1 bal 4} {id 2 bal 6} 0) (Ok {from {id 1 bal 4} into {id 2 bal 6}})))
