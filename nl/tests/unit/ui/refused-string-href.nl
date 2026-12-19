(type msg (| Open))
(fn link ((home : string)) : (Ui.node msg) (Ui.el "a" [(Ui.href home)] [(Ui.text "home")]))
