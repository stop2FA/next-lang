(defmacro when
  :usage
  "(when test:expr body:expr rest:expr ...)"
  ((_ test body rest ...) (if test (do body rest ...) ())))

(defmacro ->
  :usage
  "(-> x step rest ...)"
  ((_ x) x)
  ((_ x (f arg ...) rest ...) (-> (f x arg ...) rest ...))
  ((_ x f:ident rest ...) (-> (f x) rest ...)))

(defmacro machine
  :usage
  "(machine name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)"
  :literals
  (state on ->)
  ((_ name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)
   (splice (type name (| S ...))
     (type ev-name (| Ev ...))
     (fn step-name ((s : name) (ev : ev-name)) : name
       (match (tuple s ev)
         ((tuple S E) T)
         ...
         ...
         (_ s))))))

(machine light
  light-event
  light-step
  [Timer Fault]
  (state Red (on Timer -> Green) (on Fault -> Red))
  (state Green (on Timer -> Red)))

(defmacro swap!
  :usage
  "(swap! a:expr b:expr)"
  ((_ a b) (let ((tmp (deref a))) (do (set! a (deref b)) (set! b tmp)))))

(val swapped : unit
  (let ((tmp (ref 1))
        (other (ref 2)))
    (swap! tmp other)))
