(test "hidden: add_line accepts a line within the cap"
  (= (add_line (empty_order 5) {sku "A" qty 5 price 100})
     (Ok {cap 5 lines [{sku "A" qty 5 price 100}]})))
(test "hidden: add_line prepends to the lines"
  (= (add_line {cap 9 lines [{sku "A" qty 1 price 100}]} {sku "B" qty 2 price 7})
     (Ok {cap 9 lines [{sku "B" qty 2 price 7} {sku "A" qty 1 price 100}]})))
(test "hidden: add_line rejects a line over the cap"
  (= (add_line (empty_order 3) {sku "A" qty 4 price 100}) (Error OverCap)))
(test "hidden: add_line rejects a 1001st line"
  (= (add_line {cap 2 lines (List.init 1000 (lambda ((i : int)) {sku "x" qty 1 price 1}))} {sku "y" qty 1 price 1})
     (Error TooManyLines)))
(test "hidden: OverCap is checked before TooManyLines"
  (= (add_line {cap 2 lines (List.init 1000 (lambda ((i : int)) {sku "x" qty 1 price 1}))} {sku "y" qty 3 price 1})
     (Error OverCap)))
(test "hidden: report_total sums qty times price"
  (= (report_total {cap 1000000 lines [{sku "a" qty 2 price 150} {sku "b" qty 1 price 999} {sku "c" qty 1000000 price 1000000000}]})
     1000000000001299))
(test "hidden: the empty order totals zero" (= (report_total (empty_order 1)) 0))
