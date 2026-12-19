(type msg (| (Got unit (Outcome.t Ui.response Ui.error))))
(fn on ((k : unit) (o : (Outcome.t Ui.response Ui.error))) : msg (Got k o))
(fn refresh ((u : Url.t)) : (Ui.fx msg) (Ui.fetch () (Ui.request u) on))
