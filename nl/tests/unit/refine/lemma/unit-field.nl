(type box (record (w : {u : unit | false}) (k : int (lint-allow unrefined-int "fixture"))))
(fn mk ((n : int)) : box {w () k n})
(fn use ((b : box)) : {r : int | (= r 1)} (match b ({w k} 0)))
