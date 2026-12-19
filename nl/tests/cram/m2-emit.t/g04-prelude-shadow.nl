(fn length ((xs : (list int))) : int 0)

(fn int_of_string_opt ((s : string)) : int 0)

(fn total ((xs : (list int))) : int
  (let ((compare 1)) (+ (List.length xs) (+ (length xs) (+ compare (int_of_string_opt "x"))))))

(val parsed : (option int) (Int.of_string? "7"))
