(defmacro machine
  :usage "(machine name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)"
  :literals (state on ->)
  ((_ name ev-name step-name [Ev ...] (state S (on E -> T) ...) ...)
   (splice
     (type name (| S ...))
     (type ev-name (| Ev ...))
     (fn step-name ((s : name) (ev : ev-name)) : name
       (match (tuple s ev)
         ((tuple S E) T) ... ...
         (_ s))))))

(machine light light-event light-step
  [Timer Fault]
  (state Red   (on Timer -> Green) (on Fault -> Red))
  (state Green (on Timer -> Red)))
