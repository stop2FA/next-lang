(val min-int : int (- (neg 4611686018427387903) 1))

(fn wrap ((a : int)) : int (/ a -1))

(val m : int (wrap min-int))
