(val max_digits : int 18)

(type digit
  {d : int | (and (<= 0 d) (<= d 9))})

(type parse_error
  (| (BadChar char) (TooLong {n : int | (> n max_digits)})))

(fn digits-of ((cs : (list char))) : (result {v : (list digit) | (= (len v) (len cs))} parse_error)
  (match cs
    ([] (Ok []))
    ((:: c rest)
     (let ((d (- (Char.code c) 48)))
       (if (and (<= 0 d) (<= d 9))
         (match (digits-of rest)
           ((Ok ds) (Ok (:: d ds)))
           ((Error e) (Error e)))
         (Error (BadChar c)))))))

(fn parse-digits ((s : string)) :
  (result {v : (list digit) | (and (= (len v) (slen s)) (<= (len v) max_digits))} parse_error)
  (let ((n (String.length s)))
    (if (> n max_digits) (Error (TooLong n)) (digits-of (String.to_list s)))))

(test "parse-digits accepts digits" (= (parse-digits "0429") (Ok [0 4 2 9])))

(test "parse-digits of the empty string" (= (parse-digits "") (Ok [])))

(test "parse-digits rejects a non-digit" (= (parse-digits "12x4") (Error (BadChar 'x'))))

(test "parse-digits rejects more than max_digits"
  (= (parse-digits "1234567890123456789") (Error (TooLong 19))))
