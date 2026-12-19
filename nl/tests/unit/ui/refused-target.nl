(type msg (| Tick))
(type world (record (n : int)))
(fn init ((u : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n 0} []))
(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (tuple w []))
(fn view ((w : world)) : (Ui.node msg) (Ui.text "x"))
(fn subs ((w : world)) : (list (Ui.sub msg)) [])
(fn main ((env : Ui.env)) : unit
  (Ui.run env (Ui.make ~init:init ~update:update ~view:view ~subs:subs)))
