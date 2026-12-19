(functor F ((X : (sig (val k : {v : int | (> v 0)})))) (sig (val g : (-> (u : unit) int))) (fn g ((u : unit)) : int (/ 10 X.k)))
(module O (module Z (sig (val k : int)) (val k : int 0)))
(module A (F O.Z))
(fn main ((u : unit)) : int (A.g ()))
