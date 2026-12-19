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
