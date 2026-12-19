(type nat
  {v : int | (<= 0 v)})

(fn sum-from ((v : (array int)) (i : {i : int | (and (<= 0 i) (<= i (alen v)))})) : int
  (decreases (- (alen v) i))
  (if (= i (Array.length v)) 0 (+ (Array.get! v i) (sum-from v (+ i 1)))))

(test "sum-from 0 sums the whole array" (= (sum-from (Array.of_list [1 2 3 4]) 0) 10))

(test "sum-from a middle index sums the suffix" (= (sum-from (Array.of_list [1 2 3 4]) 2) 7))

(test "sum-from the length is 0" (= (sum-from (Array.of_list [5 6]) 2) 0))

(test "sum-from an empty array" (= (sum-from (Array.of_list []) 0) 0))
