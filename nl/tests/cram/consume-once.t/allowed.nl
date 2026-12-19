(module Conn
  (sig
    (type opened)
    (type closed)
    (type (conn s))
    (val connect : (-> string (conn opened)))
    (val send : (-> (conn opened) string (conn opened)))
    (val close : (-> (conn opened) (conn closed))))
  (type opened (| Opened))
  (type closed (| Closed))
  (type (conn s) (lint-allow consume-once "value type") (record (host : string)))
  (fn connect ((h : string)) : (conn opened) {host h})
  (fn send ((c : (conn opened)) (m : string)) : (conn opened) {host (. c host)})
  (fn close ((c : (conn opened))) : (conn closed) {host (. c host)}))

(fn send-two ((c : (Conn.conn Conn.opened))) : (Conn.conn Conn.closed)
  (let ((c1 (Conn.send c "a"))
        (c2 (Conn.send c "b")))
    (Conn.close c2)))
