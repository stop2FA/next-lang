(type reply (| (Done int) Stale) (derive to-req-json of-req-json))
(type done-params (record (id : int)) (derive route-params))
(val pattern : string "/todos/:id/done")
(val todo-done : (Route.t done-params reply) (Route.make Ui.Post pattern done-params-route-params reply-to-req-json reply-of-req-json))
