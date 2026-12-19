(type inner (record (mutable n : int)))
(type out (record (i : inner)))
(measure q ((o : out)) : int (match o ({i} (. i n))))
