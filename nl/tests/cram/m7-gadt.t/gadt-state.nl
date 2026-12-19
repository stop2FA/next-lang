(type opened
  (| IsOpen))

(type closed
  (| IsClosed))

(type locked
  (| IsLocked))

(type (door s)
  (gadt (Open ((name : string)) (door opened))
    (Shut ((name : string)) (door closed))
    (Locked ((name : string) (code : int)) (door locked))))

(fn open-door ((d : (door closed))) : (door opened)
  (match d
    ((Shut name) (Open name))))

(fn close-door ((d : (door opened))) : (door closed)
  (match d
    ((Open name) (Shut name))))

(fn lock ((d : (door closed)) (code : int)) : (door locked)
  (match d
    ((Shut name) (Locked name code))))

(fn unlock ((d : (door locked)) (code : int)) : (result (door closed) (| WrongCode))
  (match d
    ((Locked name c) (if (= c code) (Ok (Shut name)) (Error WrongCode)))))

(fn door-name ((d : (door s))) : string
  (match d
    ((Open name) name)
    ((Shut name) name)
    ((Locked name c) name)))

(fn cycle ((code : int)) : (result (door opened) (| WrongCode))
  (let ((closed (Shut "front")))
    (let? ((again (unlock (lock closed 42) code))) (Ok (open-door again)))))

(test "full cycle"
  (match (cycle 42)
    ((Ok d) (= (door-name (close-door d)) "front"))
    ((Error e) false)))

(test "wrong code" (match (cycle 7) ((Ok d) false) ((Error WrongCode) true)))

(test "names" (= (door-name (lock (Shut "back") 1)) "back"))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat "\n"
      [(match (cycle 42)
         ((Ok d) (door-name d))
         ((Error e) "wrong"))
       (match (cycle 7)
         ((Ok d) (door-name d))
         ((Error e) "wrong"))
       ""])
    (Eio.Stdenv.stdout env)))
