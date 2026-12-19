(pred nonneg ((x : int)) (<= 0 x))
(type nat {v : int | (<= 0 v)})

(module Conn
  (sig
    (type opened)
    (type closed)
    (type (conn s))
    (measure quota ((c : (conn opened))) : int)
    (invariant ((c : (conn opened))) (nonneg (quota c)))
    (val connect : (-> (host : string) (q : nat) {c : (conn opened) | (= (quota c) q)}))
    (val send : (-> (c : {c : (conn opened) | (> (quota c) 0)}) (msg : string)
                    {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}))
    (val drop : (-> (c : (conn opened)) (conn opened)))
    (val close : (-> (c : (conn opened)) (conn closed))))
  (type opened (| Opened))
  (type closed (| Closed))
  (type (conn s) (record (host : string) (left : int)))
  (measure quota ((c : (conn s))) : int (match c ({left} left)))
  (fn connect ((host : string) (q : nat)) : {c : (conn opened) | (= (quota c) q)}
    {host host left q})
  (fn send ((c : {c : (conn opened) | (> (quota c) 0)}) (msg : string))
    : {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}
    {c with left (- (. c left) 1)})
  (fn drop ((c : (conn opened))) : (conn opened)
    {c with left (- (. c left) 1)})
  (fn close ((c : (conn opened))) : (conn closed)
    {host (. c host) left (. c left)}))
