(val max_cents : int 1000000000000000)

(type cents {v : int | (and (<= 0 v) (<= v max_cents))})

(type account (record (id : int) (bal : cents)))

(type moved (record (from : account) (into : account)))

(type xfer_error (| (Insufficient cents cents) WouldExceedCap))

(fn transfer ((a : account) (b : account) (amt : cents))
  : (result {r : moved | (and (= (. (. r from) bal) (- (. a bal) amt))
                              (= (. (. r into) bal) (+ (. b bal) amt))
                              (= (+ (. (. r from) bal) (. (. r into) bal))
                                 (+ (. a bal) (. b bal))))}
            xfer_error)
  (if (< (. a bal) amt)
      (Error (Insufficient (. a bal) amt))
      (if (> amt (- max_cents (. b bal)))
          (Error WouldExceedCap)
          (Ok {from {a with bal (- (. a bal) amt)}
               into {b with bal (+ (. b bal) amt)}}))))
