(type msg (| (Got (-> int int) (Outcome.t Ui.response Ui.error))))
(fn reload ((s : (Ui.slot (-> int int) string)) (u : Url.t)) : (Ui.fx msg)
  (match (Ui.load s (lambda ((n : int)) n) (Ui.request u) (lambda ((k : (-> int int)) (o : (Outcome.t Ui.response Ui.error))) (Got k o)))
    ((tuple _ f) f)))
