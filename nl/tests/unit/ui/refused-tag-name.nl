(type msg (| Tick))
(fn view ((u : unit)) : (Ui.node msg) (Ui.el "div" [] [(Ui.el "script" [] [])]))
