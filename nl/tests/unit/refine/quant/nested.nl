(type line (record (qty : int (lint-allow unrefined-int "fixture")) (parts : (list int))))
(fn f ((ls : {ls : (list line) | (forall ((x : line)) ls (forall ((y : int)) (. x parts) (<= y 3)))})) : int 0)
