(type line (record (qty : int (lint-allow unrefined-int "fixture"))))
(type order (record (cap : int) (lines : (list line))))
(fn add ((o : {o : order | (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))}) (l : {l : line | (<= (. l qty) (. o cap))}))
  : {r : order | (forall ((x : line)) (. r lines) (<= (. x qty) (. r cap)))}
  {o with lines (:: l (. o lines))})
