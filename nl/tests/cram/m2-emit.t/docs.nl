(type point (record (x : float) (y : float)))

(val origin : point {x 0.0 y 0.0})

(fn norm ((p : point)) : float
  (Float.sqrt (+. (*. (. p x) (. p x)) (*. (. p y) (. p y)))))
