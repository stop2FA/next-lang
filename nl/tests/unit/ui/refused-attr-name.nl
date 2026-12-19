(type msg (| Tick))
(fn view ((u : unit)) : (Ui.node msg) (Ui.el "a" [(Ui.attr "href" "/x") (Ui.attr "title" "x")] []))
