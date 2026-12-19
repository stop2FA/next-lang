(type nat {v : int | (<= 0 v)})
(type (box a) (record (item : a) (tag : int)))
(fn bad ((p : (box nat))) : (box nat) {p with item -1})
(fn bad2 ((p : (box int))) : (box nat) p)
