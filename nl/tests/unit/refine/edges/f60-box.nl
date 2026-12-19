(type nat {v : int | (<= 0 v)})
(type (box a) (| (Box a)))
(fn f ((b : (box int))) : (box nat) b)
